# process-backend-uiop

UIOP backend for [`process-protocol`](https://github.com/egao1980/process-protocol) (≥ 0.13.0; option semantics are documented there).

```lisp
(asdf:load-system "process-backend-uiop")
(stack-process:run '("uname" "-s"))
```

## How it maps the protocol

- **Missing programs.** On Unix, CCL and ECL can report a failed launch as a child exit. For direct commands, `run` and `launch` check for a missing file before starting the child and signal `process-error`. Relative paths use the child's working directory. This check preserves real exit codes, including 1 and 71. It cannot detect a file removed after the check.
- **Closing stdin.** When UIOP supplies one two-way stream for both pipes, the handle exposes the two sides separately. Closing `(stack-process:stdin handle)` delivers EOF to the child while `(stack-process:stdout handle)` remains readable.

- **`run`** feeds string, octet and stream input to stdin through a pipe and a writer thread on SBCL and CCL (elsewhere through a 0600 temp file, so no other user can read it: process-protocol#29), and captures stdout / stderr as bytes: output is exact (`:octets`, default) or decoded only when `:output :string` asks. Input strings are encoded with `:external-format` (`:utf-8`); octet input is written as is. On SBCL and CCL stdout and stderr are **pipes**, each drained by its own thread, so the child never sees a regular file it did not open (a sandboxed child may be denied `fstat` on one: macOS Seatbelt, where `cat` then fails — [compute-backend-seatbelt#2](https://github.com/egao1980/compute-backend-seatbelt/issues/2)). `run` returns once the child exited **and** both pipes reached EOF, so a background descendant that keeps stdout open keeps `run` waiting (as `$(…)` in a shell); `:timeout` is one deadline for the child and both pipes (`process-timeout-error`, `continue` moves it `:timeout` from now; leaving kills the child, its tree with `:process-group t`). Other implementations use temp files because UIOP does not reliably expose separate binary streams there.
- **`:env`** is merged into the inherited environment (`sb-ext:posix-environ` on SBCL, `miser-sys:environment` on Miser, then `:environment`; Miser needs a UIOP port that passes `:environment`, 0.5.1). `:env-mode :replace` passes `:env` alone. Program lookup uses the parent's `PATH`. Other Unix Lisps get the same semantics through `/usr/bin/env [-i] [-u NAME] NAME=VALUE … cmd`; on Windows the other Lisps signal for `:env`: `process-error`.
- **`launch :element-type :octets`** asks UIOP for `(unsigned-byte 8)` pipes. SBCL's pipes are bivalent: `read-byte` / `read-sequence` on octet vectors work, `stream-element-type` still says `character`.
- **`:timeout`** polls the child. On expiry: `process-timeout-error` with a `continue` restart (wait another `:timeout`). `run` kills (`SIGKILL` / `TerminateProcess`) and reaps the child on any other exit; `wait` leaves it running.

- **`:process-group t`** (`launch`, `run`): Unix (SBCL) — SBCL's `spawn()` already makes a child whose stdin is not inherited a process-group leader; the backend refuses `:input :interactive` and checks `getpgid(pid) = pid` after the launch, signalling `process-group-error` otherwise. Other Unix Lisps: `supports-p :process-group` is NIL and the option signals `process-group-error`. Windows (SBCL): the child is put in a new job object right after `CreateProcess` (kernel32 `CreateJobObjectW` / `AssignProcessToJobObject` through `sb-alien`, no native library); its descendants inherit the job.
- **`kill :tree t`**: Unix `killpg(pid, SIGTERM)` (`SIGKILL` with `:force t`), also after the shell itself exited. Windows (SBCL): `TerminateJobObject` (always forced, exit code 1), also after the shell itself exited; `kill` returns once every process that was in the job has exited (each one waited on, up to 10 s), so their open files and working directories are released and can be deleted at once ([#21](https://github.com/egao1980/process-backend-uiop/issues/21)). A plain `wait` waits for the direct child only. `taskkill /T` is not used there: an MSYS / Cygwin fork+exec (Git for Windows `sh`) leaves the exec'd program with a Windows parent pid that has already exited, so a parent-pid walk misses it ([#13](https://github.com/egao1980/process-backend-uiop/issues/13)). Limit: a grandchild the child starts before the backend assigns the job (right after `CreateProcess` returns) escapes it; an MSYS `sh` takes far longer than that to start (UIOP cannot start the child suspended). Other Windows Lisps, or a failed assignment: `taskkill /T /F /PID pid` while the child runs, with the MSYS gap above. A handle launched without `:process-group t` gets `process-group-error` with a `continue` restart (kill the direct child only).
- **`run :process-group t :timeout n`**: leaving `run` early (timeout, unwind) SIGKILLs the group / terminates the job (`taskkill /T` fallback), then reaps the child.
- **`pid`**: `uiop:process-info-pid`, cached at launch. `supports-p`: `:pid` always, `:process-group` on SBCL and on Windows.

OCI: `ghcr.io/egao1980/cl-systems/process-backend-uiop:0.5.1`

- **`:output-limit`** (0.4.0): each drain thread keeps at most that many bytes, then closes its end of the pipe (the child gets SIGPIPE / EPIPE); file capture (ECL, ABCL, …) keeps the first bytes and kills the child once a file passes the limit. The fourth value of `run` lists the cut streams.
- **`:shell t`** takes a string only; a list signals `process-error` (#39).
- **Batch files on Windows** (`.bat`, `.cmd`): the line goes to `cmd.exe /e:ON /v:OFF /d /c` with every argument quoted for cmd (`"` doubled, `%` neutralised), as Rust std does since CVE-2024-24576; an argument holding NUL, CR or LF signals `process-error` (#40).
- **`kill` after the child was reaped** signals nothing: its pid may belong to another process. `kill :tree t` then signals the group only if it still had members at the reap (#40).
- **`kill :signal` / `process-send-signal`** (0.5.0, process-protocol 0.13.0): Unix SBCL, ECL and CCL send the numeric signal to the direct child, skipping a child already reaped (#40 lifetime check). SBCL Unix with `:tree t` sends to the launch-time process group, even after the leader exited, using the same group-lifetime check; a handle launched without `:process-group t` signals `process-group-error` with a `continue` restart that sends the same signal to the direct child only. An explicit signal never falls back to termination. Windows: UIOP / SBCL cannot launch a child in a new console process group yet, so signal delivery signals `process-not-supported`; targeted Ctrl+Break needs that group.

## License

MIT
