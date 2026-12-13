---
name: address-review
description: Address code review comments and reply to them
disable-model-invocation: true
---

# Address code review comments

Fetch the current pull request's thread-aware review state with `gh`. Evaluate
each unresolved comment on its merit: fix valid findings (adding or updating
tests for behavioural fixes), reply to every unresolved comment with concrete
repository evidence when no change is needed, and resolve threads only after
pushing and verifying the reply and any fix.

Follow `AGENTS.md` for generated files, versioning, `NEWS.md`, snapshots,
coverage, validation, and PR delivery. Follow `update-dependencies` when a
comment affects dependencies or the R version (updating every aligned
declaration and generated surface), and `maintain-ci` when it affects GitHub
Actions. Report the live PR and check state without claiming in-progress CI is
green.
