# Province x industry x month panel for the multi-variable model.
# Sourced by src/regression_multi.R. Builds `prov_panel` (2020-01..2022-12) and `nat_x`.
source("src/analysis.R")
contact <- c("food", "apparel", "health_education_leisure", "mobility")
rg <- "data/regressors"

ps <- read.csv("data/card_spending_by_province_korea_2014_2022.csv")
ps <- ps[grepl("^KR-[0-9]+$", ps$unit_code) | ps$unit_code == "national", ]
stopifnot(all(is.finite(ps$amount_local) & ps$amount_local > 0))
ps$date <- as.Date(paste0(ps$month, "01"), "%Y%m%d")
ps$month_id <- month_id(ps$date)
ps$season <- ps$month %% 100
lny <- read.csv(file.path(rg, "lunar_new_year.csv"))
hd <- as.Date(unlist(lapply(as.Date(lny$lunar_new_year_day), function(d) d + -1:1)), origin = "1970-01-01")
hs <- table(format(hd, "%Y%m")) / 3
ps$lny <- as.numeric(hs[as.character(ps$month)]); ps$lny[is.na(ps$lny)] <- 0

# Same counterfactual as the national model: 2014-2019 trend + month + Lunar New Year share.
ps <- do.call(rbind, lapply(split(ps, list(ps$unit_code, ps$category), drop = TRUE), function(g) {
  g <- g[order(g$date), ]
  g$y <- log(g$amount_local)
  fit <- lm(y ~ month_id + factor(season) + lny, data = g[g$date < onset, ])
  g$gap <- g$y - predict(fit, newdata = g)
  g$base_amount <- exp(predict(fit, newdata = g))
  g
}))

# Province regressors ------------------------------------------------------------------------
pop <- c("KR-11"=9.51,"KR-26"=3.35,"KR-27"=2.39,"KR-28"=2.95,"KR-29"=1.44,"KR-30"=1.45,
         "KR-31"=1.12,"KR-41"=13.57,"KR-42"=1.54,"KR-43"=1.60,"KR-44"=2.12,"KR-45"=1.79,
         "KR-46"=1.83,"KR-47"=2.63,"KR-48"=3.31,"KR-49"=0.68)  # millions, 2021 resident registration
pc <- read.csv(file.path(rg, "province_covid_monthly.csv"))
pc$lc_p <- log1p(pc$new_cases / pop[pc$unit_code])      # log(1 + cases per million)
pc$ld_p <- log1p(pc$new_deaths / pop[pc$unit_code])
wx <- read.csv(file.path(rg, "province_weather_monthly.csv"))
# Weather anomalies against each province-month 2014-2019 climatology.
wx$season <- wx$month %% 100
clim <- aggregate(cbind(tmean, rain_days, hot_days) ~ unit_code + season, wx[wx$month < 202001, ], mean)
wx <- merge(wx, clim, by = c("unit_code", "season"), suffixes = c("", "_clim"))
wx$t_anom <- wx$tmean - wx$tmean_clim
wx$rain_anom <- wx$rain_days - wx$rain_days_clim
wx$hot_anom <- wx$hot_days - wx$hot_days_clim

# National regressors (vary by month only) ---------------------------------------------------
ox <- read.csv(file.path(rg, "oxcgrt_subindicators_monthly.csv"))
ox <- ox[ox$country_code == "KOR", ]
cd <- read.csv("data/covid_daily.csv")
cd <- cd[cd$country_code == "KOR", ]
cd$month <- as.integer(format(as.Date(cd$date), "%Y%m"))
vax <- aggregate(cbind(full = owid_people_fully_vaccinated_per_hundred,
                       boost = owid_total_boosters_per_hundred) ~ month, cd,
                 function(x) max(c(0, x), na.rm = TRUE), na.action = na.pass)
fr <- read.csv(file.path(rg, "fred_markets_monthly.csv"))
fv <- function(n) { d <- fr[fr$name == n, ]; setNames(d$value, d$month) }
pre_mean <- function(v) mean(v[as.integer(names(v)) %/% 100 == 2019])
mob <- read.csv(file.path(rg, "google_mobility_national_monthly.csv"))
cci <- read.csv(file.path(rg, "consumer_confidence_korea_oecd.csv"))
relief <- read.csv(file.path(rg, "relief_payments.csv"))
relief <- relief[relief$country == "Korea", ]
months <- sort(unique(ps$month[ps$month >= 202001]))
md <- as.Date(paste0(months, "01"), "%Y%m%d")
mdays <- as.integer(format(seq(md[1], by = "month", length.out = length(md) + 1)[-1] - 1, "%d"))
relief_share <- sapply(seq_along(months), function(i) {
  days <- seq(md[i], by = "day", length.out = mdays[i])
  mean(Reduce(`|`, lapply(seq_len(nrow(relief)), function(j)
    days >= as.Date(relief$start_date[j]) & days <= as.Date(relief$end_date[j]))))
})
kospi <- fv("kospi"); krw <- fv("krw_usd"); brent <- fv("brent")
nat_x <- data.frame(
  month = months, month_index = seq_along(months),
  s = ox$stringency[match(months, ox$month)] / 100,
  school = ox$C1[match(months, ox$month)] / 3, work = ox$C2[match(months, ox$month)] / 3,
  events = ox$C3[match(months, ox$month)] / 2, gather = ox$C4[match(months, ox$month)] / 4,
  stayhome = ox$C6[match(months, ox$month)] / 3, travel = ox$C8[match(months, ox$month)] / 4,
  masks = ox$H6[match(months, ox$month)] / 4, econ_support = ox$economic_support[match(months, ox$month)] / 100,
  vax_full = vax$full[match(months, vax$month)] / 100, boost = vax$boost[match(months, vax$month)] / 100,
  kospi = log(kospi[as.character(months)] / pre_mean(kospi)),
  krw = log(krw[as.character(months)] / pre_mean(krw)),
  brent = log(brent[as.character(months)] / pre_mean(brent)),
  cci = (cci$cci[match(months, cci$month)] - 100),
  relief = relief_share)
nat_x$vax_full[is.na(nat_x$vax_full)] <- 0; nat_x$boost[is.na(nat_x$boost)] <- 0
# Months since onset: adaptation / fatigue clock.
nat_x$t_years <- (nat_x$month_index - 1) / 12

prov_panel <- ps[ps$month >= 202001 & ps$unit_code != "national", c("unit_code", "unit_name", "category", "month", "month_id",
                                       "season", "gap", "amount_local", "base_amount")]
prov_panel <- merge(prov_panel, pc[c("unit_code", "month", "lc_p", "ld_p")], by = c("unit_code", "month"), all.x = TRUE)
prov_panel$lc_p[is.na(prov_panel$lc_p)] <- 0; prov_panel$ld_p[is.na(prov_panel$ld_p)] <- 0
prov_panel <- merge(prov_panel, wx[c("unit_code", "month", "tmean", "t_anom", "rain_anom", "hot_anom")],
                    by = c("unit_code", "month"))
prov_panel <- merge(prov_panel, nat_x, by = "month")
prov_panel$ct <- as.integer(prov_panel$category %in% contact)
prov_panel$capital <- as.integer(prov_panel$unit_code %in% c("KR-11", "KR-28", "KR-41"))
prov_panel$pop <- pop[prov_panel$unit_code]
prov_panel <- prov_panel[order(prov_panel$unit_code, prov_panel$category, prov_panel$month), ]
stopifnot(nrow(prov_panel) == 16 * 7 * 36, !anyNA(prov_panel[c("gap", "lc_p", "t_anom", "s")]))
