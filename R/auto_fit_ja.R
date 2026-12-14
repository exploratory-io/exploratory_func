# Japanese text of the Auto Fit report cells (tam#41427 PRD gap 20).
#
# This file is ASCII only (the R/ source rule): every Japanese string is a \uXXXX escape.
# It is one table of English key -> Japanese text.
# The key is the English text, with
# {name} placeholders for the values the tidier fills in (numbers keep the format the
# English text gives them).
#
# tidy_auto_fit(language = "ja") reads this table for the text cells of the checks,
# settings, features, winner_params and summary_numbers types. An English text with no
# entry here is shown as it is.

AUTO_FIT_JA <- c(
  # Metric names, as the property dialog words them. RMSE, MAE, AUC and PR AUC are statistics' names
  # that stay English in Japanese, so they have no entry.
  "R Squared" = "R2\u4e57",
  "F1 Score" = "F1\u30b9\u30b3\u30a2",
  "Accuracy" = "\u6b63\u89e3\u7387",
  "Balanced Accuracy" = "\u5747\u8861\u6b63\u89e3\u7387",
  "Macro AUC" = "\u30de\u30af\u30ed AUC",
  "Overfitting" = "\u904e\u5b66\u7fd2",
  "Sampling" = "\u30b5\u30f3\u30d7\u30ea\u30f3\u30b0",
  "Rows evaluated" = "\u8a55\u4fa1\u306b\u4f7f\u3063\u305f\u884c",
  "Failed candidates" = "\u5931\u6557\u3057\u305f\u5019\u88dc",
  "Time limit" = "\u6642\u9593\u306e\u4e0a\u9650",
  "Improvement vs noise" = "\u6539\u5584\u5e45\u3068\u3070\u3089\u3064\u304d\u306e\u6bd4\u8f03",
  "Leak suspicion" = "\u30ea\u30fc\u30af\u306e\u7591\u3044",
  "Date column" = "\u65e5\u4ed8\u5217",
  "Model failures" = "\u30e2\u30c7\u30eb\u306e\u5931\u6557",
  "Test vs CV gap" = "\u30c6\u30b9\u30c8\u3068CV\u306e\u5dee",
  "No candidate finished, so there is no best model to check." = "\u5b8c\u4e86\u3057\u305f\u5019\u88dc\u304c\u306a\u3044\u305f\u3081\u3001\u78ba\u8a8d\u3059\u308b\u6700\u826f\u30e2\u30c7\u30eb\u304c\u3042\u308a\u307e\u305b\u3093\u3002",
  "There are no test rows, so the CV score was not checked against a test score." = "\u30c6\u30b9\u30c8\u7528\u306e\u884c\u304c\u306a\u3044\u305f\u3081\u3001CV\u30b9\u30b3\u30a2\u3068\u30c6\u30b9\u30c8\u30b9\u30b3\u30a2\u306e\u6bd4\u8f03\u306f\u884c\u3044\u307e\u305b\u3093\u3067\u3057\u305f\u3002",
  "The test score ({test}) is worse than the CV score ({cv}) by more than {pct}%." = "\u30c6\u30b9\u30c8\u30b9\u30b3\u30a2\uff08{test}\uff09\u304cCV\u30b9\u30b3\u30a2\uff08{cv}\uff09\u3088\u308a{pct}%\u4ee5\u4e0a\u60aa\u5316\u3057\u3066\u3044\u307e\u3059\u3002",
  "CV and test scores are close." = "CV\u30b9\u30b3\u30a2\u3068\u30c6\u30b9\u30c8\u30b9\u30b3\u30a2\u306f\u8fd1\u3044\u5024\u3067\u3059\u3002",
  "Evaluated on {used} sampled rows ({total} in total)." = "\u5168{total}\u884c\u306e\u3046\u3061\u3001\u30b5\u30f3\u30d7\u30ea\u30f3\u30b0\u3057\u305f{used}\u884c\u3067\u8a55\u4fa1\u3057\u307e\u3057\u305f\u3002",
  "All {used} rows were used." = "\u3059\u3079\u3066\u306e\u884c\uff08{used} \u884c\uff09\u3092\u4f7f\u3044\u307e\u3057\u305f\u3002",
  "The baseline was scored on {n} fewer rows." = "\u30d9\u30fc\u30b9\u30e9\u30a4\u30f3\u306f{n}\u884c\u5c11\u306a\u3044\u884c\u3067\u8a55\u4fa1\u3055\u308c\u307e\u3057\u305f\u3002",
  "Every candidate was scored on the same rows." = "\u3059\u3079\u3066\u306e\u5019\u88dc\u3092\u540c\u3058\u884c\u3067\u8a55\u4fa1\u3057\u307e\u3057\u305f\u3002",
  "{n} candidates failed and are not ranked." = "{n}\u4ef6\u306e\u5019\u88dc\u304c\u5931\u6557\u3057\u305f\u305f\u3081\u3001\u9806\u4f4d\u306b\u306f\u542b\u307e\u308c\u3066\u3044\u307e\u305b\u3093\u3002",
  "No candidate failed." = "\u5931\u6557\u3057\u305f\u5019\u88dc\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
  "The run stopped before every trial ran; {n} candidates were cut short and are not listed." = "\u3059\u3079\u3066\u306e\u8a66\u884c\u304c\u7d42\u308f\u308b\u524d\u306b\u5b9f\u884c\u304c\u505c\u6b62\u3057\u307e\u3057\u305f\u3002\u9014\u4e2d\u3067\u6253\u3061\u5207\u3089\u308c\u305f{n}\u4ef6\u306e\u5019\u88dc\u306f\u4e00\u89a7\u306b\u542b\u307e\u308c\u3066\u3044\u307e\u305b\u3093\u3002",
  "{n} were running when the time limit was reached." = "\u3046\u3061{n}\u4ef6\u306f\u3001\u6642\u9593\u306e\u4e0a\u9650\u306b\u9054\u3057\u305f\u6642\u70b9\u3067\u5b9f\u884c\u4e2d\u3067\u3057\u305f\u3002",
  "{n} were stopped early by the iteration or tree limit that keeps a fit within the time left." = "\u3046\u3061{n}\u4ef6\u306f\u3001\u6b8b\u308a\u6642\u9593\u306b\u53ce\u3081\u308b\u305f\u3081\u306e\u53cd\u5fa9\u56de\u6570\u307e\u305f\u306f\u6728\u306e\u6570\u306e\u4e0a\u9650\u3067\u65e9\u3081\u306b\u6253\u3061\u5207\u3089\u308c\u307e\u3057\u305f\u3002",
  "{n} were running when the run was stopped." = "\u3046\u3061{n}\u4ef6\u306f\u3001\u5b9f\u884c\u3092\u505c\u6b62\u3057\u305f\u6642\u70b9\u3067\u5b9f\u884c\u4e2d\u3067\u3057\u305f\u3002",
  "Every trial finished within the time limit." = "\u3059\u3079\u3066\u306e\u8a66\u884c\u304c\u6642\u9593\u306e\u4e0a\u9650\u5185\u306b\u5b8c\u4e86\u3057\u307e\u3057\u305f\u3002",
  "No candidate finished, so there is no improvement to compare." = "\u5b8c\u4e86\u3057\u305f\u5019\u88dc\u304c\u306a\u3044\u305f\u3081\u3001\u6539\u5584\u5e45\u3092\u6bd4\u8f03\u3067\u304d\u307e\u305b\u3093\u3002",
  "No baseline finished, so the improvement could not be compared." = "\u5b8c\u4e86\u3057\u305f\u30d9\u30fc\u30b9\u30e9\u30a4\u30f3\u304c\u306a\u3044\u305f\u3081\u3001\u6539\u5584\u5e45\u3092\u6bd4\u8f03\u3067\u304d\u307e\u305b\u3093\u3067\u3057\u305f\u3002",
  "The default settings with the original columns won, so there is no improvement to compare." = "\u65e2\u5b9a\u306e\u8a2d\u5b9a\u30fb\u5143\u306e\u5217\u306e\u30e2\u30c7\u30eb\u304c\u6700\u826f\u3060\u3063\u305f\u305f\u3081\u3001\u6bd4\u8f03\u3059\u308b\u6539\u5584\u5e45\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
  "The spread between folds is not available, so the improvement could not be compared." = "\u30d5\u30a9\u30fc\u30eb\u30c9\u9593\u306e\u3070\u3089\u3064\u304d\u3092\u8a08\u7b97\u3067\u304d\u306a\u3044\u305f\u3081\u3001\u6539\u5584\u5e45\u3092\u6bd4\u8f03\u3067\u304d\u307e\u305b\u3093\u3067\u3057\u305f\u3002",
  "The improvement over the default settings is larger than the variation between folds (improvement {improvement}, SD between folds {sd})" = "\u65e2\u5b9a\u306e\u8a2d\u5b9a\u304b\u3089\u306e\u6539\u5584\u5e45\u306f\u3001\u30d5\u30a9\u30fc\u30eb\u30c9\u9593\u306e\u3070\u3089\u3064\u304d\u3088\u308a\u5927\u304d\u304f\u306a\u3063\u3066\u3044\u307e\u3059\uff08\u6539\u5584\u5e45 {improvement}\u3001\u30d5\u30a9\u30fc\u30eb\u30c9\u9593\u306eSD {sd}\uff09",
  "The improvement over the default settings is within the noise of the cross validation (improvement {improvement}, SD between folds {sd})" = "\u65e2\u5b9a\u306e\u8a2d\u5b9a\u3068\u306e\u5dee\u306f\u3001\u3070\u3089\u3064\u304d\u306e\u7bc4\u56f2\u3067\u3059\uff08\u6539\u5584\u5e45 {improvement}\u3001\u30d5\u30a9\u30fc\u30eb\u30c9\u9593\u306eSD {sd}\uff09",
  "No candidate finished, so there is nothing to check." = "\u5b8c\u4e86\u3057\u305f\u5019\u88dc\u304c\u306a\u3044\u305f\u3081\u3001\u78ba\u8a8d\u3059\u308b\u5bfe\u8c61\u304c\u3042\u308a\u307e\u305b\u3093\u3002",
  "No column looks like it leaks the answer." = "\u7b54\u3048\u3092\u6f0f\u3089\u3057\u3066\u3044\u305d\u3046\u306a\u5217\u306f\u898b\u3064\u304b\u308a\u307e\u305b\u3093\u3067\u3057\u305f\u3002",
  "The {metric} is {score}, which is close to perfect" = "{metric}\u304c{score}\u3068\u3001\u307b\u307c\u5b8c\u74a7\u306a\u5024\u3067\u3059",
  "'{column}' has {pct}% of the total importance" = "\u300c{column}\u300d\u304c\u91cd\u8981\u5ea6\u5168\u4f53\u306e{pct}%\u3092\u5360\u3081\u3066\u3044\u307e\u3059",
  "; " = "\uff1b",
  "{reasons}. Check that {suspect} is not a value that is only known after the outcome." = "{reasons}\u3002{suspect}\u304c\u3001\u7d50\u679c\u304c\u5206\u304b\u3063\u305f\u5f8c\u306b\u3057\u304b\u5f97\u3089\u308c\u306a\u3044\u5024\u306b\u306a\u3063\u3066\u3044\u306a\u3044\u304b\u78ba\u8a8d\u3057\u3066\u304f\u3060\u3055\u3044\u3002",
  "no column" = "\u8a72\u5f53\u3059\u308b\u5217",
  "The test rows may differ from the training rows (for example a change over time). Try an order or group split." = "\u30c6\u30b9\u30c8\u7528\u306e\u884c\u304c\u30c8\u30ec\u30fc\u30cb\u30f3\u30b0\u30c7\u30fc\u30bf\u3068\u7570\u306a\u3063\u3066\u3044\u308b\u53ef\u80fd\u6027\u304c\u3042\u308a\u307e\u3059\uff08\u305f\u3068\u3048\u3070\u6642\u9593\u306e\u7d4c\u904e\u306b\u3088\u308b\u5909\u5316\uff09\u3002\u9806\u5e8f\u5206\u5272\u307e\u305f\u306f\u30b0\u30eb\u30fc\u30d7\u5206\u5272\u3092\u8a66\u3057\u3066\u304f\u3060\u3055\u3044\u3002",
  "{model}: package unavailable or no trial ran, model not checked." = "{model}: \u30d1\u30c3\u30b1\u30fc\u30b8\u304c\u4f7f\u3048\u306a\u3044\u304b\u8a66\u884c\u304c\u5b9f\u884c\u3055\u308c\u306a\u304b\u3063\u305f\u305f\u3081\u3001\u3053\u306e\u30e2\u30c7\u30eb\u306f\u78ba\u8a8d\u3067\u304d\u307e\u305b\u3093\u3067\u3057\u305f\u3002",
  "{model}: all trials failed ({n} of {total})." = "{model}: \u3059\u3079\u3066\u306e\u8a66\u884c\u304c\u5931\u6557\u3057\u307e\u3057\u305f\uff08{total}\u4ef6\u4e2d{n}\u4ef6\uff09\u3002",
  "{model}: {n} of {total} trials failed." = "{model}: {total}\u4ef6\u306e\u8a66\u884c\u306e\u3046\u3061{n}\u4ef6\u304c\u5931\u6557\u3057\u307e\u3057\u305f\u3002",
  "Reason: {reason}" = "\u7406\u7531: {reason}",
  "Target" = "\u76ee\u7684\u5909\u6570",
  "Data frame" = "\u30c7\u30fc\u30bf\u30d5\u30ec\u30fc\u30e0",
  "Models" = "\u30e2\u30c7\u30eb",
  "Metric" = "\u8a55\u4fa1\u6307\u6a19",
  "Split" = "\u5206\u5272",
  "Cross validation folds" = "\u4ea4\u5dee\u691c\u8a3c\u306e\u30d5\u30a9\u30fc\u30eb\u30c9\u6570",
  "Time limit (minutes)" = "\u6642\u9593\u306e\u4e0a\u9650\uff08\u5206\uff09",
  "Rows used" = "\u4f7f\u7528\u3057\u305f\u884c\u6570",
  "Candidates evaluated" = "\u8a55\u4fa1\u3057\u305f\u5019\u88dc\u6570",
  "Predictors" = "\u8aac\u660e\u5909\u6570\u306e\u6570",
  "Training rows" = "\u30c8\u30ec\u30fc\u30cb\u30f3\u30b0\u30c7\u30fc\u30bf\u306e\u884c\u6570",
  "Test rows" = "\u30c6\u30b9\u30c8\u7528\u306e\u884c\u6570",
  "Rows sampled" = "\u30b5\u30f3\u30d7\u30ea\u30f3\u30b0",
  "Trials per model" = "\u30e2\u30c7\u30eb\u3054\u3068\u306e\u8a66\u884c\u6570",
  "Time used (minutes)" = "\u4f7f\u7528\u6642\u9593\uff08\u5206\uff09",
  "Seed" = "\u30b7\u30fc\u30c9",
  "Yes ({used} of {total})" = "\u306f\u3044\uff08{total}\u884c\u4e2d{used}\u884c\uff09",
  "No" = "\u3044\u3044\u3048",
  "group by {group}, test rate {rate}" = "{group}\u3067\u30b0\u30eb\u30fc\u30d7\u5206\u5272\u3001\u30c6\u30b9\u30c8\u5272\u5408 {rate}",
  "by column {column}" = "{column}\u5217\u3067\u5206\u5272",
  "{split}, test rate {rate}" = "{split}\u3001\u30c6\u30b9\u30c8\u5272\u5408 {rate}",
  "random" = "\u30e9\u30f3\u30c0\u30e0",
  "stratified" = "\u5c64\u5316",
  "ordered" = "\u9806\u5e8f",
  "Original" = "\u5143\u306e\u5217",
  "Missing Flag" = "\u6b20\u640d\u30d5\u30e9\u30b0",
  "Frequency Encoding" = "\u983b\u5ea6\u30a8\u30f3\u30b3\u30fc\u30c7\u30a3\u30f3\u30b0",
  "Target Encoding" = "\u76ee\u7684\u5909\u6570\u30a8\u30f3\u30b3\u30fc\u30c7\u30a3\u30f3\u30b0",
  "Date Parts" = "\u65e5\u4ed8\u306e\u8981\u7d20",
  "Kept" = "\u6b8b\u3057\u305f",
  "Dropped" = "\u5916\u3057\u305f",
  "Random Forest" = "\u30e9\u30f3\u30c0\u30e0\u30d5\u30a9\u30ec\u30b9\u30c8",
  "TRUE when {source} is missing" = "{source}\u304c\u6b20\u640d\u306e\u3068\u304dTRUE",
  "share of rows per value of {source}" = "{source}\u306e\u5024\u3054\u3068\u306e\u884c\u306e\u5272\u5408",
  "target rate or mean per value of {source}, out-of-fold on training rows" = "{source}\u306e\u5024\u3054\u3068\u306e\u76ee\u7684\u5909\u6570\u306e\u6bd4\u7387\u307e\u305f\u306f\u5e73\u5747\uff08\u30c8\u30ec\u30fc\u30cb\u30f3\u30b0\u30c7\u30fc\u30bf\u3067\u306f\u30d5\u30a9\u30fc\u30eb\u30c9\u5916\u306e\u5024\u3092\u4f7f\u7528\uff09",
  "the date as a number, year, month, day, day of week, day of year and hour of {source}" = "{source}\u306e\u6642\u9593\uff08\u6570\u5024\uff09\u3001\u5e74\u3001\u6708\u3001\u65e5\u3001\u66dc\u65e5\u3001\u5e74\u5185\u901a\u7b97\u65e5\u3001\u6642",
  "the date as a number, year, month, day, day of week and day of year of {source}" = "{source}\u306e\u6642\u9593\uff08\u6570\u5024\uff09\u3001\u5e74\u3001\u6708\u3001\u65e5\u3001\u66dc\u65e5\u3001\u5e74\u5185\u901a\u7b97\u65e5",
  "the date as a number, year, month, day, day of week, day of year and hour (date-time only) of {source}" = "{source}\u306e\u6642\u9593\uff08\u6570\u5024\uff09\u3001\u5e74\u3001\u6708\u3001\u65e5\u3001\u66dc\u65e5\u3001\u5e74\u5185\u901a\u7b97\u65e5\u3001\u6642\uff08\u65e5\u6642\u306e\u5217\u306e\u307f\uff09",
  "No sampling: all {used} rows with a target value were used." = "\u76ee\u7684\u5909\u6570\u306b\u5024\u304c\u3042\u308b\u3059\u3079\u3066\u306e\u884c\uff08{used} \u884c\uff09\u3092\u4f7f\u3044\u307e\u3057\u305f\u3002",
  "Missing target" = "\u76ee\u7684\u5909\u6570\u306e\u6b20\u640d",
  "{n} rows with a missing target were removed before the run." = "\u76ee\u7684\u5909\u6570\u304c\u6b20\u640d\u3057\u3066\u3044\u308b{n}\u884c\u306f\u3001\u5b9f\u884c\u306e\u524d\u306b\u9664\u304d\u307e\u3057\u305f\u3002",
  "Rows removed (missing target)" = "\u9664\u3044\u305f\u884c\u6570\uff08\u76ee\u7684\u5909\u6570\u306e\u6b20\u640d\uff09",
  "{model}: the package could not be loaded, so the model was left out of the run." = "{model}: \u30d1\u30c3\u30b1\u30fc\u30b8\u3092\u8aad\u307f\u8fbc\u3081\u306a\u304b\u3063\u305f\u305f\u3081\u3001\u3053\u306e\u30e2\u30c7\u30eb\u306f\u5b9f\u884c\u304b\u3089\u5916\u3057\u307e\u3057\u305f\u3002",
  "The date column {columns} is used with a {split} split. To predict future rows, use the ordered split with the date column as its order column: it tests on the latest rows, which gives a more realistic test score." = "\u65e5\u4ed8\u5217 {columns} \u304c\u4f7f\u308f\u308c\u3066\u3044\u307e\u3059\u304c\u3001\u5206\u5272\u306f{split}\u3067\u3059\u3002\u5c06\u6765\u306e\u884c\u3092\u4e88\u6e2c\u3059\u308b\u5834\u5408\u306f\u3001\u9806\u5e8f\u306e\u5206\u5272\u3067\u4e26\u3073\u9806\u306e\u5217\u306b\u305d\u306e\u65e5\u4ed8\u306e\u5217\u3092\u9078\u3093\u3067\u304f\u3060\u3055\u3044\u3002\u6700\u65b0\u306e\u884c\u3067\u30c6\u30b9\u30c8\u3059\u308b\u305f\u3081\u3001\u3088\u308a\u73fe\u5b9f\u7684\u306a\u30c6\u30b9\u30c8\u30b9\u30b3\u30a2\u304c\u5f97\u3089\u308c\u307e\u3059\u3002",
  "ordered by {column}, test rate {rate}" = "{column}\u306e\u9806\u5e8f\u3067\u5206\u5272\u3001\u30c6\u30b9\u30c8\u5272\u5408 {rate}",
  "rounds (median of each fold early stop)" = "\u30e9\u30a6\u30f3\u30c9\u6570\uff08\u5404\u30d5\u30a9\u30fc\u30eb\u30c9\u306e\u65e9\u671f\u7d42\u4e86\u306e\u4f4d\u7f6e\u306e\u4e2d\u592e\u5024\uff09",
  "{name} (upper limit; early stopping picks the rounds)" = "{name}\uff08\u4e0a\u9650\u3002\u30e9\u30a6\u30f3\u30c9\u6570\u306f\u65e9\u671f\u7d42\u4e86\u3067\u6c7a\u307e\u308b\uff09",
  "settings" = "\u8a2d\u5b9a",
  "default" = "\u65e2\u5b9a\u306e\u8a2d\u5b9a",
  "none" = "\u306a\u3057",
  "Best model" = "\u6700\u826f\u30e2\u30c7\u30eb",
  "CV score" = "CV\u30b9\u30b3\u30a2",
  "Test score" = "\u30c6\u30b9\u30c8\u30b9\u30b3\u30a2",
  "Improvement over default settings" = "\u65e2\u5b9a\u306e\u8a2d\u5b9a\u304b\u3089\u306e\u6539\u5584\u5e45",
  "How the run ended" = "\u7d42\u4e86\u306e\u7406\u7531",
  "Candidates and time" = "\u5019\u88dc\u6570\u3068\u6240\u8981\u6642\u9593",
  "Original columns" = "\u5143\u306e\u5217",
  "With automatic features" = "\u81ea\u52d5\u7279\u5fb4\u91cf\u3042\u308a",
  "{model} ({features})" = "{model}\uff08{features}\uff09",
  "{n} candidates, {minutes} minutes" = "{n}\u5019\u88dc\u3001{minutes}\u5206",
  "{n} candidates" = "{n}\u5019\u88dc",
  "Models tried at once" = "\u540c\u6642\u306b\u8a66\u3057\u305f\u30e2\u30c7\u30eb\u306e\u6570",
  "Parallel run" = "\u4e26\u5217\u5b9f\u884c",
  "Ran the candidates one at a time because the parallel workers could not be used." = "\u4e26\u5217\u306e\u4f5c\u696d\u30d7\u30ed\u30bb\u30b9\u3092\u4f7f\u3048\u306a\u304b\u3063\u305f\u305f\u3081\u3001\u5019\u88dc\u3092 1 \u3064\u305a\u3064\u8a66\u3057\u307e\u3057\u305f\u3002"
)

#' The text of a report cell in the report language, with its {name} placeholders filled.
#'
#' The English text is the key. Values are filled in one pass, so a value that itself
#' contains braces (a column name) is never read as a placeholder.
#'
#' @param text The English text, with {name} placeholders.
#' @param language "en" or "ja".
#' @param ... The placeholder values, by name (formatted by the caller).
#' @noRd
auto_fit_tr <- function(text, language = "en", ...) {
  if (identical(language, "ja") && text %in% names(AUTO_FIT_JA)) text <- AUTO_FIT_JA[[text]]
  values <- list(...)
  if (length(values) == 0) return(text)
  found <- gregexpr("\\{[A-Za-z_]+\\}", text)[[1]]
  if (found[[1]] == -1) return(text)
  starts <- as.integer(found)
  lengths <- attr(found, "match.length")
  pieces <- character(0)
  at <- 1L
  for (i in seq_along(starts)) {
    name <- substr(text, starts[[i]] + 1L, starts[[i]] + lengths[[i]] - 2L)
    pieces <- c(pieces, substr(text, at, starts[[i]] - 1L),
                if (name %in% names(values)) as.character(values[[name]]) else substr(text, starts[[i]], starts[[i]] + lengths[[i]] - 1L))
    at <- starts[[i]] + lengths[[i]]
  }
  paste0(c(pieces, substr(text, at, nchar(text))), collapse = "")
}
