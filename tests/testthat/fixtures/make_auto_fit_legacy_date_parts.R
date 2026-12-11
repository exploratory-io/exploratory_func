# Builds auto_fit_legacy_date_parts.rds: an Auto Fit result and two models made by the package
# before tam#41427 renamed the date parts (17.0.19 names such as <date>_m_ and <date>_w_).
# Run with the package at that commit: Rscript make_auto_fit_legacy_date_parts.R <pkgdir> <out.rds>
args <- commandArgs(TRUE)
suppressMessages(pkgload::load_all(args[[1]], quiet = TRUE))
set.seed(11)
n <- 120
dat <- data.frame(x = rnorm(n))
dat[["入社日"]] <- as.Date("2020-01-01") + sample(0:700, n, replace = TRUE)
dat$stamp <- as.POSIXct("2021-01-01", tz = "UTC") + sample(0:2000, n, replace = TRUE) * 3600
dat$y <- dat$x + as.integer(format(dat[["入社日"]], "%m")) / 6 + rnorm(n, sd = 0.2)
feats <- list(list(name = "auto_入社日_date_parts", kind = "date_parts", source = "入社日", params = list()),
              list(name = "auto_stamp_date_parts", kind = "date_parts", source = "stamp", params = list()))
q <- function(expr) suppressWarnings(suppressMessages(expr))
result <- q(exp_auto_fit(dat, y, x, `入社日`, stamp, models = c("xgboost", "random_forest"), cv_folds = 2,
                         trials_per_model = 1, automatic_features = "date_parts", feature_selection = "none",
                         time_limit = 120, seed = 1))
xgb <- q(exp_xgboost(dat, y, x, `入社日`, stamp, features = feats, test_rate = 0.2, seed = 1))
rf <- q(calc_feature_imp(dat, y, x, `入社日`, stamp, features = feats, test_rate = 0.2, seed = 1))
saveRDS(list(data = dat, result = result, xgboost = xgb, random_forest = rf), args[[2]], compress = "xz")
