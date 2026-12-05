# `split` argument contract for calc_feature_imp (tam #41427, PR 1a). Shared tests live in helper-split.R.
context("calc_feature_imp split argument")

run_split_contract_tests("calc_feature_imp", function(df, ...) {
  calc_feature_imp(df, ..., ntree = 5)
})
