# Regression, backtest and scenario simulation for "cases or restrictions?".
# Run from the repository root: Rscript src/regression.R
# Writes CSV and PNG files to results/regression/. The app only reads those files.
# Specifications were fixed after one exploratory pass and not tuned further
# (see README "Regression and backtest").
suppressPackageStartupMessages(library(ggplot2))
source("src/analysis.R")
source("src/covid_data.R")
set.seed(20201)
out <- "results/regression"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

contact <- c("food", "apparel", "health_education_leisure", "mobility")  # fixed a priori
industry <- read_industry_crosswalk()
labels <- setNames(industry$label_en, industry$category)

# 1. Dependent variable: log gap from each series' 2014-2019 trend + season baseline --------
# The baseline also carries the share of the three-day Lunar New Year holiday (eve, day,
# day after) that falls in each month, so January/February shifts do not look like shocks.
baseline_gap <- function(g, amount = g$amount_local, fit_before = onset, holiday = TRUE) {
  g$y <- log(amount)
  f <- if (holiday) y ~ month_id + factor(season) + lny else y ~ month_id + factor(season)
  fit <- lm(f, data = g[g$date < fit_before, ])
  g$gap <- g$y - predict(fit, newdata = g)
  g
}
spending <- read_spending()
lny <- read.csv("data/regressors/lunar_new_year.csv")
holiday_days <- as.Date(unlist(lapply(as.Date(lny$lunar_new_year_day), function(d) d + -1:1)), origin = "1970-01-01")
holiday_share <- table(format(holiday_days, "%Y%m")) / 3
spending$lny <- as.numeric(holiday_share[as.character(spending$month)])
spending$lny[is.na(spending$lny)] <- 0
stopifnot(all(tapply(spending$lny, spending$month %/% 100, sum) > 0))
cpi <- read.csv("data/card_comparison/korea_taiwan_cpi_monthly.csv", fileEncoding = "UTF-8-BOM",
                check.names = FALSE)
cpi$month <- as.integer(sub("-", "", cpi[[1]]))
spending$cpi <- ifelse(spending$country == "Korea", cpi[["한국"]], cpi[["대만"]])[match(spending$month, cpi$month)]
gaps <- by_series(spending, function(g) {
  g <- baseline_gap(g)
  g$gap_real <- baseline_gap(g, g$amount_local / g$cpi)$gap
  # Placebo noise floor: fit on 2014-2017, score 2018-2019.
  p <- baseline_gap(g, fit_before = as.Date("2018-01-01"))
  g$placebo_rmse <- sqrt(mean(p$gap[p$month %/% 100 %in% 2018:2019]^2))
  g
}, keys = c("country", "category", "capital_area"))

# 2. Regressors -----------------------------------------------------------------------------
covid <- summarize_covid_monthly(read_covid_daily())
population <- c(Korea = covid_population[["KOR"]], Taiwan = covid_population[["TWN"]])
covid$lc <- log1p(pmax(covid$cases, 0) / population[covid$country] * 1e6)
covid$lc[is.na(covid$lc) & covid$month_id == month_id(as.Date("2020-01-01"))] <- 0  # JHU starts 22 Jan
covid$s <- covid$stringency / 100
covid$s_lag <- covid$s[match(paste(covid$country, covid$month_id - 1L), paste(covid$country, covid$month_id))]
covid$s_lag[is.na(covid$s_lag)] <- 0  # December 2019: no restrictions
# Severity. ld: log(1 + deaths per million). cfr3: deaths / cases over the current and two
# previous months (absorbs the 2-3 week death lag); missing when those cases total < 100.
covid$ld <- log1p(pmax(covid$deaths, 0) / population[covid$country] * 1e6)
covid$ld[is.na(covid$ld) & covid$month_id == month_id(as.Date("2020-01-01"))] <- 0
roll3 <- function(x, country) ave(ifelse(is.na(x), 0, x), country, FUN = function(v)
  stats::filter(v, rep(1, 3), sides = 1))
covid <- covid[order(covid$country, covid$month_id), ]
cases3 <- roll3(covid$cases, covid$country); deaths3 <- roll3(covid$deaths, covid$country)
covid$lcfr <- ifelse(cases3 >= 100 & deaths3 > 0, log(deaths3 / cases3), NA)
covid$cfr3 <- ifelse(cases3 >= 100, deaths3 / cases3, NA)
# Relief payments: share of the month's days inside a programme's spending window.
relief <- read.csv("data/regressors/relief_payments.csv")
relief_days <- do.call(rbind, lapply(seq_len(nrow(relief)), function(i)
  data.frame(country = relief$country[i], date = seq(as.Date(relief$start_date[i]), as.Date(relief$end_date[i]), by = "day"))))
relief_days$month_id <- month_id(relief_days$date)
covid$relief <- 0
r <- aggregate(list(days = relief_days$date), relief_days[c("country", "month_id")], length)
at <- match(paste(r$country, r$month_id), paste(covid$country, covid$month_id))
covid$relief[at] <- r$days / vapply(covid$covid_date[at], function(d) as.integer(format(seq(d, by = "month", length.out = 2)[2] - 1, "%d")), integer(1))
# Consumer confidence (Korea; long-term average 100), centred. Forecasting model only.
cci <- read.csv("data/regressors/consumer_confidence_korea_oecd.csv")
covid$cci <- (cci$cci[match(covid$month_id, month_id(as.Date(paste0(cci$month, "01"), "%Y%m%d")))] - 100)

panel <- function(country, area = "national") {
  d <- gaps[gaps$country == country & gaps$capital_area == area & gaps$month >= 202001, ]
  d <- merge(d, covid[c("country", "month_id", "s", "s_lag", "lc", "ld", "lcfr", "cfr3", "relief", "cci")], by = c("country", "month_id"))
  d$ct <- as.integer(d$category %in% contact)
  d$brk <- as.integer(d$month >= 202102)
  d[order(d$month, d$category), ]
}
korea <- panel("Korea")
taiwan <- panel("Taiwan")
stopifnot(nrow(korea) == 252L, !anyNA(korea[c("gap", "s", "lc")]))

# 3. Estimation helpers ---------------------------------------------------------------------
# Cluster-robust (CR1) covariance, clusters = months.
cluster_vcov <- function(fit, cluster) {
  X <- model.matrix(fit); u <- residuals(fit)
  bread <- solve(crossprod(X))
  meat <- crossprod(rowsum(X * u, cluster))
  G <- length(unique(cluster)); n <- nrow(X); k <- ncol(X)
  G / (G - 1) * (n - 1) / (n - k) * bread %*% meat %*% bread
}
# Self-check: one row per cluster reproduces HC1.
local({
  f <- lm(gap ~ s, korea); X <- model.matrix(f); u <- residuals(f); n <- nrow(X)
  hc1 <- n / (n - 2) * solve(crossprod(X)) %*% crossprod(X * u) %*% solve(crossprod(X))
  stopifnot(isTRUE(all.equal(cluster_vcov(f, seq_len(n)), hc1, check.attributes = FALSE)))
})
# Self-check: the log gap matches historical_projection() (same baseline formula).
local({
  g <- subset(spending, country == "Korea" & capital_area == "national" & category == "food")
  g <- g[order(g$date), ]
  h <- historical_projection(g)
  stopifnot(isTRUE(all.equal(baseline_gap(g, holiday = FALSE)$gap, log(h$index / h$projected))))
})

fit_table <- function(formula, data, model, cluster = data$month) {
  fit <- lm(formula, data)
  se <- sqrt(diag(cluster_vcov(fit, cluster)))
  b <- coef(fit)
  keep <- !grepl("^category", names(b))
  data.frame(model = model, term = names(b)[keep], estimate = b[keep], se = se[keep],
             t = b[keep] / se[keep],
             # Small-cluster inference: t with G - 1 degrees of freedom.
             p = 2 * pt(-abs(b[keep] / se[keep]), length(unique(cluster)) - 1),
             n = nobs(fit), clusters = length(unique(cluster)),
             r2 = summary(fit)$r.squared, row.names = NULL)
}

f_m1 <- gap ~ 0 + category + s + s:ct + lc + ct:lc
f_cases <- gap ~ 0 + category + lc + ct:lc
f_strict <- gap ~ 0 + category + s + s:ct
# Round 2 (pre-specified before running; README): severity, relief payments, consumer confidence.
f_severity <- gap ~ 0 + category + ld + ld:ct
f_strict_severity <- gap ~ 0 + category + s + s:ct + ld + ld:ct
f_strict_relief <- gap ~ 0 + category + s + s:ct + relief + relief:ct
f_forecast <- gap ~ 0 + category + s + s:ct + ld + ld:ct + relief + relief:ct + cci
m1 <- lm(f_m1, korea)
# Pre-specified fallback for S1/S2: first differences of gap, s and lc, cumulated from the
# last training gap with observed regressors (a conditional forecast).
first_diff <- function(d) {
  d <- d[order(d$category, d$month), ]
  lagged <- function(x) ave(x, d$category, FUN = function(v) c(NA, head(v, -1)))
  transform(d, dgap = gap - lagged(gap), ds = s - lagged(s), dlc = lc - lagged(lc))
}
f_fd <- dgap ~ 0 + ds + ds:ct + dlc + ct:dlc
predict_fd <- function(train, test) {
  fit <- lm(f_fd, first_diff(train))
  all <- first_diff(rbind(train[train$month == max(train$month), ], test))
  all$step <- ifelse(is.na(all$dgap), 0, predict(fit, all))
  all$pred <- ave(all$step, all$category, FUN = cumsum) +
    ave(all$gap, all$category, FUN = function(v) v[1])
  all <- all[all$month > max(train$month), ]
  all$pred[match(paste(test$month, test$category), paste(all$month, all$category))]
}

# Month-block bootstrap of M1 coefficients (resample whole months).
months <- unique(korea$month)
boot_coef <- t(replicate(2000, {
  pick <- sample(months, replace = TRUE)
  d <- do.call(rbind, lapply(pick, function(m) korea[korea$month == m, ]))
  c(coef(lm(f_m1, d))[c("s", "s:ct", "lc", "ct:lc")], setNames(coef(lm(f_strict, d))[c("s", "s:ct")], c("a_s", "a_s:ct")))
}))
boot_coef <- boot_coef[complete.cases(boot_coef), ]  # drop rank-deficient resamples
cat("bootstrap resamples kept:", nrow(boot_coef), "\n")

# 4. Coefficient tables: M1, R1 (zone difference), R2 (Taiwan), R3 (lag, CPI) ---------------
cap <- panel("Korea", "capital"); non <- panel("Korea", "non_capital")
zones <- merge(cap[c("month", "month_id", "category", "gap", "ct")],
               non[c("month", "category", "gap")], by = c("month", "category"), suffixes = c("_c", "_n"))
zones$d_gap <- zones$gap_c - zones$gap_n
zc <- read_zone_cases()
zc <- zc[zc$country == "Korea", ]
zl <- function(area) log1p(pmax(zc$cases_per_million[zc$capital_area == area], 0))[
  match(zones$month_id, zc$month_id[zc$capital_area == area])]
zones$d_lc <- zl("capital") - zl("non_capital")
lv <- read_distancing_levels()
lvl <- function(area) lv$level[lv$capital_area == area][match(zones$month_id, lv$month_id[lv$capital_area == area])]
zones$d_level <- lvl("capital") - lvl("non_capital")
zone_levels <- zones[!is.na(zones$d_level) & !is.na(zones$d_lc), ]
zone_cases <- zones[!is.na(zones$d_lc), ]

korea_r3 <- transform(korea, gap = gap_real)
coefficients <- rbind(
  fit_table(f_m1, korea, "M1 Korea national"),
  fit_table(f_strict, korea, "M1a stringency only"),
  fit_table(f_cases, korea, "M1b cases only"),
  fit_table(d_gap ~ 0 + category + d_level + d_level:ct + d_lc + ct:d_lc, zone_levels,
            "R1 Korea capital minus non-capital (levels)"),
  fit_table(d_gap ~ 0 + category + d_lc + ct:d_lc, zone_cases, "R1b capital minus non-capital (cases only)"),
  fit_table(gap ~ 0 + category + category:brk + s + s:ct + lc + ct:lc, taiwan, "R2 Taiwan national + break"),
  fit_table(gap ~ 0 + category + s_lag + s_lag:ct + lc + ct:lc, korea, "R3a stringency lagged 1 month"),
  fit_table(f_m1, korea_r3, "R3b CPI-deflated spending"),
  fit_table(f_fd, first_diff(korea)[!is.na(first_diff(korea)$dgap), ], "F1 first differences",
            cluster = first_diff(korea)$month[!is.na(first_diff(korea)$dgap)]))
coefficients <- rbind(coefficients,
  fit_table(f_severity, korea, "M2 deaths only"),
  fit_table(f_strict_severity, korea, "M3 stringency + deaths"),
  fit_table(f_strict_relief, korea, "M4 stringency + relief"),
  fit_table(gap ~ 0 + category + s + s:ct + lc + lcfr + lc:ct + lcfr:ct, korea[!is.na(korea$lcfr), ],
            "D cases and fatality rate (in-sample)",
            cluster = korea$month[!is.na(korea$lcfr)]))
coefficients <- coefficients[!grepl("brk", coefficients$term), ]
# Wald tests that cases and the fatality rate carry equal weight (deaths-not-cases hypothesis).
d_fit <- lm(gap ~ 0 + category + s + s:ct + lc + lcfr + lc:ct + lcfr:ct, korea[!is.na(korea$lcfr), ])
d_v <- cluster_vcov(d_fit, korea$month[!is.na(korea$lcfr)])
wald <- function(w, label) {
  b <- coef(d_fit)
  names(w) <- vapply(names(w), function(n) { parts <- strsplit(n, ":")[[1]]
    if (n %in% names(b)) n else paste(rev(parts), collapse = ":") }, "")
  est <- sum(w * b[names(w)]); se <- sqrt(drop(t(w) %*% d_v[names(w), names(w)] %*% w))
  data.frame(test = label, estimate = est, se = se, p = 2 * pt(-abs(est / se), length(unique(korea$month[!is.na(korea$lcfr)])) - 1))
}
severity_tests <- rbind(
  wald(c(lc = 1, lcfr = -1), "non-contact: cases = fatality rate"),
  wald(c(lc = 1, lcfr = -1, "lc:ct" = 1, "lcfr:ct" = -1), "contact: cases = fatality rate"),
  wald(c(lc = 1, "lc:ct" = 1), "contact: cases slope"),
  wald(c(lcfr = 1, "lcfr:ct" = 1), "contact: fatality-rate slope"))
write.csv(severity_tests, file.path(out, "severity_tests.csv"), row.names = FALSE)
# Mobility validation: does stringency predict retail/recreation and transit mobility
# (Google, national monthly means)? Mobility is a mediator, so it is an outcome here only.
mob <- read.csv("data/regressors/google_mobility_national_monthly.csv")
mob <- merge(mob[mob$days >= 20, ], transform(covid, month = (month_id - 1) %/% 12 * 100 + (month_id - 1) %% 12 + 1)[c("country", "month", "s", "ld", "lc")], by = c("country", "month"))
mobility_check <- do.call(rbind, lapply(split(mob, list(mob$country, mob$place)), function(d) {
  f <- lm(mean_pct ~ s + ld, d)
  data.frame(country = d$country[1], place = d$place[1], months = nrow(d),
             stringency_per_10 = coef(f)[["s"]] / 10, deaths_log = coef(f)[["ld"]], r2 = summary(f)$r.squared)
}))
write.csv(mobility_check, file.path(out, "mobility_validation.csv"), row.names = FALSE)
bq <- apply(boot_coef, 2, quantile, c(0.05, 0.95))
coefficients$boot_lo <- coefficients$boot_hi <- NA
for (m in c("M1 Korea national", "M1a stringency only")) {
  i <- coefficients$model == m
  key <- paste0(if (m == "M1a stringency only") "a_" else "", coefficients$term[i])
  coefficients$boot_lo[i] <- bq[1, key]
  coefficients$boot_hi[i] <- bq[2, key]
}
# Leave-one-industry-out: does the contact slope hinge on one industry?
loio <- do.call(rbind, lapply(contact, function(drop)
  transform(fit_table(f_strict, korea[korea$category != drop, ], paste("M1a without", drop)), dropped = drop)))
write.csv(loio, file.path(out, "leave_one_industry_out.csv"), row.names = FALSE)
write.csv(coefficients, file.path(out, "coefficients.csv"), row.names = FALSE)

# 5. Rolling-origin backtest (protocol fixed in README before running) ----------------------
origins <- c(202101, 202104, 202107, 202110, 202201, 202204, 202207)
add_months <- function(m, k) { id <- (m %/% 100) * 12 + m %% 100 - 1 + k; (id %/% 12) * 100 + id %% 12 + 1 }
predict_models <- function(train, test) {
  last3 <- tapply(train$gap[train$month >= add_months(max(train$month), -2)],
                  train$category[train$month >= add_months(max(train$month), -2)], mean)
  data.frame(test[c("month", "category", "gap")],
             M1 = predict(lm(f_m1, train), test),
             stringency_only = predict(lm(f_strict, train), test),
             cases_only = predict(lm(f_cases, train), test),
             pre_covid_baseline = 0,
             industry_mean = tapply(train$gap, train$category, mean)[test$category],
             persistence_3m = last3[test$category],
             M1_first_difference = predict_fd(train, test),
             severity_only = predict(lm(f_severity, train), test),
             stringency_severity = predict(lm(f_strict_severity, train), test),
             stringency_relief = predict(lm(f_strict_relief, train), test),
             forecast_all = predict(lm(f_forecast, train), test))
}
model_names <- c("M1", "stringency_only", "cases_only", "pre_covid_baseline", "industry_mean",
                 "persistence_3m", "M1_first_difference", "severity_only", "stringency_severity",
                 "stringency_relief", "forecast_all")
bt <- do.call(rbind, lapply(origins, function(o) {
  test <- korea[korea$month >= o & korea$month < add_months(o, 6), ]
  cbind(origin = o, predict_models(korea[korea$month < o, ], test))
}))
rmse <- function(e) sqrt(mean(e^2)); mae <- function(e) mean(abs(e))
by_origin <- do.call(rbind, lapply(split(bt, bt$origin), function(d)
  data.frame(origin = d$origin[1], model = model_names,
             rmse = sapply(model_names, function(m) rmse(d$gap - d[[m]])),
             mae = sapply(model_names, function(m) mae(d$gap - d[[m]])), row.names = NULL)))
summary_bt <- data.frame(model = model_names,
                         rmse = sapply(model_names, function(m) rmse(bt$gap - bt[[m]])),
                         mae = sapply(model_names, function(m) mae(bt$gap - bt[[m]])), row.names = NULL)
summary_bt$skill_vs_baseline <- 1 - summary_bt$rmse / summary_bt$rmse[summary_bt$model == "pre_covid_baseline"]
write.csv(by_origin, file.path(out, "backtest_by_origin.csv"), row.names = FALSE)
write.csv(summary_bt, file.path(out, "backtest_summary.csv"), row.names = FALSE)
write.csv(bt, file.path(out, "backtest_predictions.csv"), row.names = FALSE)

# S4 transfer: Korea M1 coefficients predict Taiwan's within-regime change (Apr-Dec 2021 vs Feb-Mar 2021).
tw <- taiwan[taiwan$month >= 202102 & taiwan$month <= 202112, ]
tw$pred <- predict(m1, transform(tw, category = category))
ref <- tw[tw$month <= 202103, ]
tw <- tw[tw$month >= 202104, ]
tw$actual_change <- tw$gap - tapply(ref$gap, ref$category, mean)[tw$category]
tw$pred_change <- tw$pred - tapply(ref$pred, ref$category, mean)[tw$category]
transfer <- tw[c("month", "category", "s", "lc", "actual_change", "pred_change")]
write.csv(transfer, file.path(out, "transfer_taiwan.csv"), row.names = FALSE)

g <- function(m) summary_bt$rmse[summary_bt$model == m]
wins <- sapply(split(by_origin, by_origin$origin), function(d)
  d$rmse[d$model == "stringency_only"] < d$rmse[d$model == "cases_only"])
criteria <- data.frame(
  criterion = c("S1 skill vs pre-COVID baseline >= 25%", "S2 M1 beats industry mean",
                "S3 stringency-only beats cases-only in >= 5 of 7 origins",
                "S4a transfer correlation > 0", "S4b transfer RMSE <= no change",
                "Info: M1 beats 3-month persistence",
                "Fallback F1: first-difference model beats industry mean"),
  value = c(summary_bt$skill_vs_baseline[1], g("M1") / g("industry_mean"), sum(wins),
            cor(transfer$actual_change, transfer$pred_change),
            rmse(transfer$actual_change - transfer$pred_change) / rmse(transfer$actual_change),
            g("M1") / g("persistence_3m"), g("M1_first_difference") / g("industry_mean")),
  pass = c(summary_bt$skill_vs_baseline[1] >= 0.25, g("M1") < g("industry_mean"), sum(wins) >= 5,
           cor(transfer$actual_change, transfer$pred_change) > 0,
           rmse(transfer$actual_change - transfer$pred_change) <= rmse(transfer$actual_change),
           g("M1") < g("persistence_3m"), g("M1_first_difference") < g("industry_mean")))
write.csv(criteria, file.path(out, "backtest_criteria.csv"), row.names = FALSE)

# Round 2 rule: a challenger improves on its incumbent only if pooled RMSE <= 0.95 x the
# incumbent's and it wins at least 5 of 7 origins.
improves <- function(challenger, incumbent) {
  w <- sum(sapply(split(by_origin, by_origin$origin), function(d)
    d$rmse[d$model == challenger] < d$rmse[d$model == incumbent]))
  data.frame(challenger = challenger, incumbent = incumbent, rmse_ratio = g(challenger) / g(incumbent),
             origin_wins = w, pass = g(challenger) <= 0.95 * g(incumbent) && w >= 5)
}
round2 <- rbind(improves("severity_only", "cases_only"), improves("stringency_severity", "stringency_only"),
                improves("stringency_relief", "stringency_only"), improves("forecast_all", "stringency_only"))
write.csv(round2, file.path(out, "backtest_round2.csv"), row.names = FALSE)

# 6. Scenarios -------------------------------------------------------------------------------
# Driven by the stringency-only model (M1a): a deviation from the plan, justified because M1
# failed S2 (its case terms added forecast noise). M1's point estimate is kept as a sensitivity.
# Effects are relative to no restrictions, in % of the pre-COVID baseline.
pct_band <- function(x) 100 * (exp(c(mid = unname(median(x)), lo = unname(quantile(x, 0.05)), hi = unname(quantile(x, 0.95)))) - 1)
slope <- function(ct) boot_coef[, "a_s"] + boot_coef[, "a_s:ct"] * ct
m1_slope <- function(ct) unname(coef(m1)["s"] + coef(m1)["s:ct"] * ct)
groups <- c("non-contact", "contact-intensive")
k_cov <- covid[covid$country == "Korea" & covid$month_id >= month_id(as.Date("2020-01-01")), ]
t_cov <- covid[covid$country == "Taiwan" & covid$month_id >= month_id(as.Date("2020-01-01")), ]
grid <- do.call(rbind, lapply(c(10, 20, 40, 60, 80), function(st) do.call(rbind, lapply(0:1, function(ct)
  data.frame(stringency = st, group = groups[ct + 1], t(pct_band(slope(ct) * st / 100)),
             m1_point = 100 * (exp(m1_slope(ct) * st / 100) - 1))))))
# Korea with Taiwan's monthly stringency path (difference vs actual Korea).
swap <- do.call(rbind, lapply(0:1, function(ct)
  data.frame(month = k_cov$covid_date, korea_s = 100 * k_cov$s, taiwan_s = 100 * t_cov$s, group = groups[ct + 1],
             t(apply(slope(ct) %o% (t_cov$s - k_cov$s), 2, pct_band)),
             m1_point = 100 * (exp(m1_slope(ct) * (t_cov$s - k_cov$s)) - 1))))
# Short shock: 12 months at 25, months 4-6 at 70.
shock_s <- c(rep(0.25, 3), rep(0.7, 3), rep(0.25, 6))
shock <- do.call(rbind, lapply(0:1, function(ct)
  data.frame(month_index = 1:12, stringency = 100 * shock_s, group = groups[ct + 1],
             t(apply(slope(ct) %o% shock_s, 2, pct_band)))))
write.csv(grid, file.path(out, "scenario_grid.csv"), row.names = FALSE)
write.csv(swap, file.path(out, "scenario_korea_taiwan_stringency.csv"), row.names = FALSE)
write.csv(shock, file.path(out, "scenario_short_shock.csv"), row.names = FALSE)
# 7. Figures --------------------------------------------------------------------------------
korea$fit <- fitted(m1)
p1 <- ggplot(korea, aes(date)) + geom_line(aes(y = 100 * (exp(gap) - 1), colour = "Actual")) +
  geom_line(aes(y = 100 * (exp(fit) - 1), colour = "M1 fit"), linetype = 2) +
  facet_wrap(~ labels[category], ncol = 4) + geom_hline(yintercept = 0, colour = "grey60") +
  labs(x = NULL, y = "% vs pre-COVID trend", colour = NULL,
       title = "Korea: spending gap vs pre-COVID baseline and M1 fit") + theme_minimal()
ggsave(file.path(out, "fit_korea.png"), p1, width = 11, height = 5.5, dpi = 150)
p2 <- ggplot(summary_bt, aes(reorder(model, rmse), rmse)) + geom_col(fill = "#2b6cb0") + coord_flip() +
  labs(x = NULL, y = "Pooled RMSE (log gap), 7 origins x 6 months",
       title = "Rolling-origin backtest, Korea 2021-2022") + theme_minimal()
ggsave(file.path(out, "backtest_rmse.png"), p2, width = 7, height = 4, dpi = 150)
p3 <- ggplot(swap, aes(month, mid, ymin = lo, ymax = hi, fill = group, colour = group)) +
  geom_ribbon(alpha = 0.2, colour = NA) + geom_line() + geom_hline(yintercept = 0, colour = "grey60") +
  labs(x = NULL, y = "% change vs actual Korea", fill = NULL, colour = NULL,
       title = "If Korea had followed Taiwan's restriction path (90% bootstrap band)") + theme_minimal()
ggsave(file.path(out, "scenario_swap.png"), p3, width = 9, height = 4.5, dpi = 150)

cat("\n== Coefficients ==\n"); print(coefficients[c("model", "term", "estimate", "se", "t", "n")], digits = 3)
cat("\n== Backtest ==\n"); print(summary_bt, digits = 3)
cat("\n== Criteria ==\n"); print(criteria, digits = 3)
cat("\n== Round 2 ==\n"); print(round2, digits = 3)
cat("\n== Severity tests ==\n"); print(severity_tests, digits = 3)
cat("\n== Mobility validation ==\n"); print(mobility_check, digits = 3, row.names = FALSE)
cat("\n== Leave one industry out (s:ct) ==\n"); print(loio[loio$term == "s:ct", c("dropped", "estimate", "se", "p")], digits = 3)
cat("\n== Grid ==\n"); print(grid, digits = 3)
cat("\n== Swap, mean over 2020-2021 ==\n"); print(aggregate(cbind(mid, lo, hi, m1_point) ~ group, swap[swap$month < as.Date("2022-01-01"), ], mean), digits = 3)
cat("\n== Placebo RMSE (national) ==\n")
print(unique(gaps[gaps$capital_area == "national", c("country", "category", "placebo_rmse")]), digits = 2, row.names = FALSE)
