# `split` argument contract for exp_lightgbm (tam #41427, PR 1a). Shared tests live in helper-split.R.
context("exp_lightgbm split argument")

run_split_contract_tests("exp_lightgbm", function(df, ...) {
  exp_lightgbm(df, ..., nrounds = 3)
})
