# `split` argument contract for exp_catboost (tam #41427, PR 1a). Shared tests live in helper-split.R.
context("exp_catboost split argument")

run_split_contract_tests("exp_catboost", function(df, ...) {
  exp_catboost(df, ..., iterations = 3)
})
