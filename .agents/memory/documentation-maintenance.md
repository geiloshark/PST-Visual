---
name: Documentation-only maintenance
description: Keep package help repairs separate from scientific changes and native-runtime verification.
---

Documentation-only work must preserve executable simulation expressions, even
when the review reveals unrelated legacy interfaces or runtime problems.
Describe unsupported legacy interfaces explicitly rather than repairing them
as part of a help-file change.

**Why:** The user authorised correcting and regenerating help without changing
simulation behaviour, after earlier concern about unrelated changes breaking R code.

**How to apply:** Compare parsed functional source before and after editing.
Check generated help and examples separately from package installation.
Source-only roxygen generation can succeed without native simulation
dependencies; it is not evidence that the installed package or RTMB works.
