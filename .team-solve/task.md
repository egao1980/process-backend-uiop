---
system: process-backend-uiop
test-system: process-backend-uiop/tests
brief: ../cl-stack/docs/capabilities/process.md
---

# Targeted Ctrl+Break on Windows (process-backend-uiop#45)

Implement the brief's section "Targeted Ctrl+Break on Windows (process-backend-uiop#45)". The brief text is on the cl-stack branch `agent/ctrl-break-contract-45a7`. The tests are `tests/ctrl-break-test.lisp`.

## Where it runs

- The new tests run on **SBCL on Windows only** and skip elsewhere. A green run on another OS says nothing about this slice.
- Run `cl-repo test` on a Windows machine, or on a `windows-latest` job. The checker's verdict must come from there.
- `group-child-keeps-the-launch-contract` passes before the work starts: it guards what the new launch path must keep.

## What to build

1. In `src/sbcl-windows.lisp`: start a `:process-group t` child with `CreateProcessW` through `sb-alien`, as the brief says. A child without `:process-group` keeps the UIOP path.
2. `src/child.lisp` is the seam. `src/abcl.lisp` shows a child that is not a UIOP process-info: the same `%child-*` functions over an own class. On SBCL Windows both kinds exist, so these functions dispatch there.
3. The Windows branch of `process-send-signal`.
4. `%attach-job` after launch goes away for these children: the job is assigned before the child runs.
5. README, version 0.10.0. In process-protocol: the `process-send-signal` docstring and the two README passages that name #45.
6. A demo in `cl-stack-demos/harness/child-signal`.

## Rules

- Public interface only: no `sb-win32::`, `sb-impl::` or `uiop/launch-program::` symbol. `sb-alien` and kernel32 are fine.
- No new dependency.
- `tests/`, this file and the brief are sealed.
- The race fix of #60 stays: wait on a handle the backend owns.
