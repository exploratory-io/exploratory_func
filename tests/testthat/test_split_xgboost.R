# `split` argument contract for exp_xgboost (tam #41427, PR 1a). Shared tests live in helper-split.R.
context("exp_xgboost split argument")

run_split_contract_tests("exp_xgboost", function(df, ...) {
  exp_xgboost(df, ..., nrounds = 3)
})
