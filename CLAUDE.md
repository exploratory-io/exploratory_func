# exploratory_func

## Rounding: use `base::round()`

This package defines its own `round()` that follows the user's rounding setting.
In `R/`, always write `base::round()` for computation. A bare `round(` is allowed
only for display text and user-facing counts, and the file must be listed in
`ROUND_FOLLOW_SITES` in `tests/testthat/test_round_mode.R`.

## Git hooks

Run once per clone, before the first commit:

    git config core.hooksPath tools/githooks

The `pre-commit` hook rejects a bare `round(` before it reaches CI. Do not skip it
with `--no-verify`.
