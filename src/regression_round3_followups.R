# Round 3 follow-ups: the families the pre-registration deferred (H4 vaccine pass, H9 attention,
# H13 pent-up demand, H14 mediation, H15 events; H8 PM2.5 is infeasible), the two-part B2
# backtest, leave-one-province-out, Taiwan transfer of the two-driver equation and a
# CPI-deflated N4 check. Needs results/regression/round3_state.RData (src/regression_multi.R).
# Run from the repository root: Rscript src/regression_round3_followups.R
suppressPackageStartupMessages(library(ggplot2))
source("src/multi_panel.R")
load("results/regression/round3_state.RData")  # d, nat, traits, blocks_p, blocks_n, full
set.seed(20205)
out <- "results/regression"
rg <- "data/regressors"
NB <- as.integer(Sys.getenv("NB", "2000"))

# Reuse round-3 helpers verbatim: evaluate only the function and constant definitions.
for (e in parse("src/regression_multi.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      ((is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) ||
       deparse(e[[2]]) %in% c("webb", "n_fe", "origins"))) eval(e, globalenv())
inc <- blocks_p$P0
all_terms <- unlist(blocks_p[-1])

# National block test on any national frame (same as nat_test in regression_multi.R).
nt <- function(dd, blk) {
  dd <- dd[complete.cases(design(dd, c(blocks_n$N0, blk))), ]
  X <- nat_design(dd, c(blocks_n$N0, blk)); f <- ols(dd$gap, X)
  V <- cr1(X, f$u, dd$month); idx <- ncol(X) - length(blk) + seq_along(blk)
  G <- length(unique(dd$month))
  Fst <- wald(f$b, V, idx) / length(idx)
  list(coef = data.frame(term = blk, estimate = f$b[idx], se_month = sqrt(diag(V))[idx], row.names = NULL),
       F = Fst, p = pf(Fst, length(idx), G - 1, lower.tail = FALSE), months = G)
}
days_share <- function(months, start, end) sapply(months, function(m) {
  d0 <- as.Date(paste0(m, "01"), "%Y%m%d"); dd <- seq(d0, seq(d0, by = "month", length.out = 2)[2] - 1, by = "day")
  mean(dd >= as.Date(start) & dd <= as.Date(end))
})

# 1. New national families (Holm across H4, H9, H13, H15) -------------------------------------
# H4 vaccine pass: in force 2021-11-01, suspended 2022-03-01.
nat$vpass <- days_share(nat$month, "2021-11-01", "2022-02-28")

# H9 attention: Korean Wikipedia monthly views of the COVID-19 disease article (Google Trends
# has no keyless API). The article starts in February 2020, so January 2020 is dropped.
att_file <- file.path(rg, "attention_wikipedia_ko_monthly.csv")
if (!file.exists(att_file)) {
  j <- jsonlite::fromJSON(paste0("https://wikimedia.org/api/rest_v1/metrics/pageviews/per-article/ko.wikipedia/",
                                 "all-access/user/", utils::URLencode("코로나바이러스감염증-19", reserved = TRUE),
                                 "/monthly/2020010100/2022123100"))$items
  write.csv(data.frame(month = as.integer(substr(j$timestamp, 1, 6)), views = j$views), att_file, row.names = FALSE)
}
att <- read.csv(att_file)
nat$lattn <- log(att$views[match(nat$month, att$month)])
nat$lattn <- nat$lattn - mean(unique(nat[c("month", "lattn")])$lattn, na.rm = TRUE)

# H13 pent-up demand: mean shortfall of the same industry over the previous six months.
natl <- ps[ps$unit_code == "national", c("category", "month", "gap")]
natl <- natl[order(natl$category, natl$month), ]
natl$pent <- ave(natl$gap, natl$category, FUN = function(g)
  sapply(seq_along(g), function(i) if (i <= 6) NA else -mean(pmin(g[i - 1:6], 0))))
nat$pent <- natl$pent[match(paste(nat$category, nat$month), paste(natl$category, natl$month))]

# H15 events: Chuseok holiday share (eve, day, day after) as a deviation from its 2014-2019
# calendar-month mean (the baseline only handles Lunar New Year), and a dummy for national
# elections (2020-04, 2022-03, 2022-06) and the 2022 World Cup (2022-11, 2022-12).
chuseok <- as.Date(c("2014-09-08", "2015-09-27", "2016-09-15", "2017-10-04", "2018-09-24", "2019-09-13",
                     "2020-10-01", "2021-09-21", "2022-09-10"))
ch_days <- as.Date(unlist(lapply(chuseok, function(x) x + -1:1)), origin = "1970-01-01")
ch_share <- table(format(ch_days, "%Y%m")) / 3
allm <- as.integer(format(seq(as.Date("2014-01-01"), as.Date("2022-12-01"), by = "month"), "%Y%m"))
chs <- setNames(as.numeric(ch_share[as.character(allm)]), allm); chs[is.na(chs)] <- 0
ch_norm <- tapply(chs[allm < 202001], allm[allm < 202001] %% 100, mean)
nat$chuseok_dev <- chs[as.character(nat$month)] - ch_norm[as.character(nat$month %% 100)]
nat$bigevent <- as.integer(nat$month %in% c(202004, 202203, 202206, 202211, 202212))

fam <- list(H4_vaccine_pass = c("vpass", "vpass:ct"), H9_attention = c("lattn", "lattn:ct"),
            H13_pent_up = c("pent", "pent:ct"), H15_events = c("chuseok_dev", "chuseok_dev:ct", "bigevent", "bigevent:ct"))
fam_t <- lapply(fam, function(b) nt(nat, b))
fam_tab <- data.frame(test = names(fam), F = sapply(fam_t, `[[`, "F"), p = sapply(fam_t, `[[`, "p"),
                      months = sapply(fam_t, `[[`, "months"), row.names = NULL)
fam_tab$p_holm <- p.adjust(fam_tab$p, "holm")
fam_coef <- do.call(rbind, lapply(names(fam_t), function(k) cbind(test = k, fam_t[[k]]$coef)))
write.csv(fam_tab, file.path(out, "round3_followups_families.csv"), row.names = FALSE)
write.csv(fam_coef, file.path(out, "round3_followups_family_coefficients.csv"), row.names = FALSE)

# 2. H14 mediation: stringency -> mobility -> spending (Google mobility, Feb 2020 - Oct 2022) -----
mob <- read.csv(file.path(rg, "google_mobility_national_monthly.csv"))
mob <- mob[mob$country == "Korea" & mob$place %in% c("retail_and_recreation", "transit_stations"), ]
mobm <- aggregate(mean_pct ~ month, mob, mean)
nat$mob <- mobm$mean_pct[match(nat$month, mobm$month)] / 100
med_fit <- function(dd) {
  m <- unique(dd[c("month", "s", "mob")])
  a <- coef(lm(mob ~ s, m))[["s"]]
  tot <- coef(lm(gap ~ 0 + category + s + s:ct, dd))
  dir <- coef(lm(gap ~ 0 + category + s + s:ct + mob + mob:ct, dd))
  c(a = a, total_contact = tot[["s"]] + tot[["s:ct"]], direct_contact = dir[["s"]] + dir[["s:ct"]],
    b_contact = dir[["mob"]] + dir[["ct:mob"]], indirect_contact = a * (dir[["mob"]] + dir[["ct:mob"]]))
}
nm <- nat[!is.na(nat$mob), ]
med <- med_fit(nm)
mm <- sort(unique(nm$month))
med_boot <- t(replicate(NB, {
  st <- sample(seq_len(length(mm) - 2), ceiling(length(mm) / 3), TRUE)
  pick <- mm[as.vector(sapply(st, function(s0) s0 + 0:2))]
  med_fit(do.call(rbind, lapply(pick, function(m) nm[nm$month == m, ])))
}))
med_tab <- data.frame(quantity = names(med), estimate = med,
                      lo5 = apply(med_boot, 2, quantile, .05), hi95 = apply(med_boot, 2, quantile, .95), row.names = NULL)
med_tab$share_mediated <- med[["indirect_contact"]] / med[["total_contact"]]
write.csv(med_tab, file.path(out, "round3_followups_mediation.csv"), row.names = FALSE)

# 3. B2 two-part backtest on province gaps: national part (industry-month mean of province gaps
# from national drivers) + province part (B3 cross-section, zone incumbent). -----------------
d$mbar <- ave(d$gap, d$category, d$month)
nat_part <- function(tr, te, terms) {
  a <- unique(tr[c("category", "month", "mbar")]); a <- merge(a, nat[c("category", "month", "s", "novelty", "ct")])
  b <- merge(unique(te[c("category", "month")]), nat[c("category", "month", "s", "novelty", "ct")])
  f <- ols(a$mbar, nat_design(a, terms)); f$b[is.na(f$b)] <- 0
  pr <- drop(nat_design(b, terms) %*% f$b)
  pr[match(paste(te$category, te$month), paste(b$category, b$month))]
}
b2 <- do.call(rbind, lapply(origins, function(o) {
  tr <- d[d$month < o, ]; te <- d[d$month >= o & d$month < add_months(o, 6), ]
  prov <- b3_predict(tr, te, inc)
  n0 <- nat_part(tr, te, blocks_n$N0); n2 <- nat_part(tr, te, c(blocks_n$N0, blocks_n$N2))
  rec <- tr[tr$month >= add_months(o, -3), ]
  pers <- tapply(rec$gap, paste(rec$unit_code, rec$category), mean)[paste(te$unit_code, te$category)]
  data.frame(origin = o, model = c("two_part", "two_part_novelty", "national_only", "persistence_3m"),
             rmse = c(rmse(te$gap - n0 - prov), rmse(te$gap - n2 - prov), rmse(te$gap - n0), rmse(te$gap - pers)),
             row.names = NULL)
}))
imp_b2 <- rbind(improves(b2, "two_part_novelty", "two_part"), improves(b2, "two_part", "national_only"),
                improves(b2, "two_part", "persistence_3m"))
write.csv(b2, file.path(out, "round3_followups_backtest_b2.csv"), row.names = FALSE)
write.csv(imp_b2, file.path(out, "round3_followups_backtest_b2_rules.csv"), row.names = FALSE)

# 4. Leave one province out: full province equation and the zone + local-cases fit ------------
key <- c("zone_level:ct", "lc_p", "lc_p:ct")
provs <- sort(unique(d$unit_code))
lopo <- do.call(rbind, lapply(c("none", provs), function(p) {
  dd <- d[d$unit_code != p, ]
  f1 <- full_fit(dd); f2 <- full_fit(dd, c(inc, blocks_p$P1))
  rbind(data.frame(dropped = p, model = "full", f1[f1$term %in% key, c("term", "estimate", "se_month")]),
        data.frame(dropped = p, model = "zone + local cases", f2[f2$term %in% key, c("term", "estimate", "se_month")]))
}))
lopo$t <- lopo$estimate / lopo$se_month
lopo_sum <- do.call(rbind, lapply(split(lopo[lopo$dropped != "none", ], list(lopo$model[lopo$dropped != "none"],
                                                                             lopo$term[lopo$dropped != "none"])), function(g)
  data.frame(model = g$model[1], term = g$term[1], all_data = lopo$estimate[lopo$dropped == "none" & lopo$model == g$model[1] & lopo$term == g$term[1]],
             min = min(g$estimate), max = max(g$estimate), same_sign = mean(sign(g$estimate) == sign(median(g$estimate))),
             share_abs_t_over_2 = mean(abs(g$t) > 2), most_influential = g$dropped[which.max(abs(g$estimate - median(g$estimate)))])))
write.csv(lopo, file.path(out, "round3_followups_lopo.csv"), row.names = FALSE)
write.csv(lopo_sum, file.path(out, "round3_followups_lopo_summary.csv"), row.names = FALSE)

# 5. Taiwan transfer of the two-driver equation ---------------------------------------------
# Taiwan national gaps and covid panel come from src/regression.R's own setup (run up to the
# Taiwan panel, nothing written).
rr <- new.env()
for (e in parse("src/regression.R")) { eval(e, rr); if (identical(deparse(e), 'taiwan <- panel("Taiwan")')) break }
tw <- rr$taiwan; ko <- rr$korea
cdt <- read.csv("data/covid_daily.csv"); cdt <- cdt[cdt$country_code == "TWN", ]
cdt$month <- as.integer(format(as.Date(cdt$date), "%Y%m"))
tc <- aggregate(jhu_new_confirmed ~ month, cdt, function(x) sum(x, na.rm = TRUE), na.action = na.pass)
tc$cases <- pmax(tc$jhu_new_confirmed, 1); tc$prevmax <- c(1, cummax(tc$cases)[-nrow(tc)])
tc$novelty <- pmax(0, log(tc$cases) - log(tc$prevmax))
tw$novelty <- tc$novelty[match(tw$month, tc$month)]; tw$novelty[is.na(tw$novelty)] <- 0
k2 <- lm(gap ~ 0 + category + s + s:ct + novelty + novelty:ct, nat)
k1 <- lm(gap ~ 0 + category + s + s:ct, nat)
# Inside Taiwan's post-break regime: change against February-March 2021 (as round-1 S4),
# extended through December 2022 so the 2021 alert and the 2022 Omicron records are both in.
tt <- tw[tw$month >= 202102, ]
tt$pred2 <- predict(k2, tt); tt$pred1 <- predict(k1, tt)
ref <- tt[tt$month <= 202103, ]; tt <- tt[tt$month >= 202104, ]
chg <- function(v) tt[[v]] - tapply(ref[[v]], ref$category, mean)[tt$category]
tt$actual_change <- chg("gap"); tt$pred2_change <- chg("pred2"); tt$pred1_change <- chg("pred1")
tr_tab <- do.call(rbind, lapply(list(all = rep(TRUE, nrow(tt)), contact = tt$ct == 1), function(i)
  data.frame(rmse_two_driver = rmse(tt$actual_change[i] - tt$pred2_change[i]),
             rmse_stringency_only = rmse(tt$actual_change[i] - tt$pred1_change[i]),
             rmse_no_change = rmse(tt$actual_change[i]),
             cor_two_driver = cor(tt$actual_change[i], tt$pred2_change[i]),
             cor_stringency_only = cor(tt$actual_change[i], tt$pred1_change[i]))))
tr_tab$industries <- c("all seven", "contact four")
tr_tab$ratio_two_vs_no_change <- tr_tab$rmse_two_driver / tr_tab$rmse_no_change
tr_tab$ratio_two_vs_stringency <- tr_tab$rmse_two_driver / tr_tab$rmse_stringency_only
write.csv(tt[c("month", "category", "ct", "s", "novelty", "actual_change", "pred2_change", "pred1_change")],
          file.path(out, "round3_followups_taiwan_transfer.csv"), row.names = FALSE)
# Refit on Taiwan with its February 2021 source break per industry.
twf <- lm(gap ~ 0 + category + category:brk + s + s:ct + novelty + novelty:ct, tw)
twV <- cr1(model.matrix(twf), residuals(twf), tw$month)
kV <- cr1(model.matrix(k2), residuals(k2), nat$month)
cmb <- function(f, V, a, b) c(est = sum(coef(f)[c(a, b)]), se = sqrt(sum(V[c(a, b), c(a, b)])))
coef_cmp <- rbind(
  data.frame(country = "Korea", quantity = c("stringency, contact", "record cases, contact"),
             rbind(cmb(k2, kV, "s", "s:ct"), cmb(k2, kV, "novelty", "ct:novelty"))),
  data.frame(country = "Taiwan (refit, break)", quantity = c("stringency, contact", "record cases, contact"),
             rbind(cmb(twf, twV, "s", "s:ct"), cmb(twf, twV, "novelty", "ct:novelty"))))
coef_cmp$t <- coef_cmp$est / coef_cmp$se
write.csv(cbind(tr_tab), file.path(out, "round3_followups_taiwan_rmse.csv"), row.names = FALSE)
write.csv(coef_cmp, file.path(out, "round3_followups_taiwan_coefficients.csv"), row.names = FALSE)

pl <- aggregate(cbind(actual_change, pred2_change, pred1_change) ~ month, tt[tt$ct == 1, ], mean)
pl$date <- as.Date(paste0(pl$month, "01"), "%Y%m%d")
long <- rbind(data.frame(date = pl$date, series = "Actual (Taiwan)", v = pl$actual_change),
              data.frame(date = pl$date, series = "Korea two-driver equation", v = pl$pred2_change),
              data.frame(date = pl$date, series = "Korea stringency only", v = pl$pred1_change))
p <- ggplot(long, aes(date, 100 * v, colour = series, linetype = series)) + geom_hline(yintercept = 0, colour = "grey70") +
  geom_line(linewidth = .8) +
  scale_colour_manual(values = c("Actual (Taiwan)" = "black", "Korea two-driver equation" = "#e8833a", "Korea stringency only" = "#2a6fdb")) +
  scale_linetype_manual(values = c("Actual (Taiwan)" = "solid", "Korea two-driver equation" = "solid", "Korea stringency only" = "dashed")) +
  labs(x = NULL, y = "Change vs Feb-Mar 2021 (log points x 100)", colour = NULL, linetype = NULL,
       title = "Korea's equation applied to Taiwan's contact-intensive spending",
       subtitle = sprintf("Taiwan, Apr 2021 - Dec 2022, mean of four contact industries; RMSE two-driver %.3f, stringency only %.3f, no change %.3f",
                          tr_tab$rmse_two_driver[2], tr_tab$rmse_stringency_only[2], tr_tab$rmse_no_change[2])) +
  theme_minimal(base_size = 11) + theme(legend.position = "top", plot.subtitle = element_text(size = 8))
ggsave(file.path(out, "round3_followups.png"), p, width = 8, height = 4.5, dpi = 150)

# 6. CPI-deflated national check (N4, and N2 for reference) -----------------------------------
cpi <- read.csv("data/card_comparison/korea_taiwan_cpi_monthly.csv", fileEncoding = "UTF-8-BOM", check.names = FALSE)
cpi$month <- as.integer(sub("-", "", cpi[[1]]))
pn <- ps[ps$unit_code == "national", ]
pn$real <- pn$amount_local / cpi[["한국"]][match(pn$month, cpi$month)]
stopifnot(!anyNA(pn$real))
pn <- do.call(rbind, lapply(split(pn, pn$category), function(g) {
  fit <- lm(log(real) ~ month_id + factor(season) + lny, g[g$date < onset, ])
  g$gap_real <- log(g$real) - predict(fit, g); g }))
nat_real <- nat; nat_real$gap <- pn$gap_real[match(paste(nat$category, nat$month), paste(pn$category, pn$month))]
cpi_t <- list(N4_nominal = nt(nat, blocks_n$N4), N4_real = nt(nat_real, blocks_n$N4),
              N2_nominal = nt(nat, blocks_n$N2), N2_real = nt(nat_real, blocks_n$N2))
cpi_tab <- do.call(rbind, lapply(names(cpi_t), function(k) cbind(test = k, cpi_t[[k]]$coef, F = cpi_t[[k]]$F, p = cpi_t[[k]]$p)))
write.csv(cpi_tab, file.path(out, "round3_followups_cpi.csv"), row.names = FALSE)

# 7. Summary --------------------------------------------------------------------------------
lab <- function(p) ifelse(p < 0.05, "supported", "not supported")
fc <- function(k, term) fam_coef$estimate[fam_coef$test == k & fam_coef$term == term]
r_imp <- function(i) sprintf("RMSE ratio %.3f, %d/7 wins", imp_b2$rmse_ratio[i], imp_b2$origin_wins[i])
ls_row <- function(m, term) lopo_sum[lopo_sum$model == m & lopo_sum$term == term, ]
z <- ls_row("full", "zone_level:ct"); l <- ls_row("zone + local cases", "lc_p:ct")
summary_tab <- rbind(
  data.frame(test = fam_tab$test, statistic = sprintf("F = %.2f", fam_tab$F), p = fam_tab$p_holm,
             # H13's expected sign is positive (rebound); a negative contact slope is persistence.
             verdict = ifelse(fam_tab$test == "H13_pent_up" & fam_tab$p_holm < 0.05 & fc("H13_pent_up", "pent") + fc("H13_pent_up", "pent:ct") < 0,
                              "significant, opposite sign (persistence, not rebound)", lab(fam_tab$p_holm)),
             note = c(sprintf("Holm across 4 families; contact vaccine-pass coefficient %.3f", fc("H4_vaccine_pass", "vpass") + fc("H4_vaccine_pass", "vpass:ct")),
                      sprintf("Wikipedia views proxy, Feb 2020-Dec 2022; contact coefficient %.3f per log view", fc("H9_attention", "lattn") + fc("H9_attention", "lattn:ct")),
                      sprintf("six-month mean shortfall; contact coefficient %.3f", fc("H13_pent_up", "pent") + fc("H13_pent_up", "pent:ct")),
                      sprintf("Chuseok share deviation %.3f and elections/World Cup months %.3f for non-contact, contact totals %.3f and %.3f; event months include 2020-04 and 2022-03",
                              fc("H15_events", "chuseok_dev"), fc("H15_events", "bigevent"),
                              fc("H15_events", "chuseok_dev") + fc("H15_events", "chuseok_dev:ct"), fc("H15_events", "bigevent") + fc("H15_events", "bigevent:ct")))),
  data.frame(test = "H8_PM25", statistic = NA, p = NA, verdict = "infeasible",
             note = "free CAMS PM2.5 starts 2022-08; no 2020-2022 province series without an API key"),
  data.frame(test = "H14_mediation_mobility", statistic = sprintf("indirect %.3f (90%% %.3f to %.3f)", med[["indirect_contact"]], med_tab$lo5[5], med_tab$hi95[5]),
             p = NA, verdict = ifelse(med_tab$lo5[5] > 0 | med_tab$hi95[5] < 0, "mediated", "not mediated"),
             note = sprintf("share of contact stringency effect through retail/transit mobility %.0f%%; month-block bootstrap %d", 100 * med_tab$share_mediated[1], NB)),
  data.frame(test = c("B2 two-part: novelty vs stringency", "B2 two-part vs national only", "B2 two-part vs province persistence"),
             statistic = sapply(1:3, r_imp), p = NA, verdict = ifelse(imp_b2$pass, "improves", "does not improve"),
             note = "province gaps, 7 origins x 6 months; pass = ratio <= 0.95 and >= 5/7 wins"),
  data.frame(test = c("LOPO zone_level:ct (full)", "LOPO lc_p:ct (zone + local cases)"),
             statistic = c(sprintf("range %.3f to %.3f", z$min, z$max), sprintf("range %.3f to %.3f", l$min, l$max)), p = NA,
             verdict = c(ifelse(z$same_sign == 1 & z$share_abs_t_over_2 == 1, "stable", "unstable"),
                         ifelse(l$same_sign == 1 & l$share_abs_t_over_2 == 1, "stable", "unstable")),
             note = c(sprintf("all data %.3f; |t|>2 in %.0f%% of drops; most influential %s", z$all_data, 100 * z$share_abs_t_over_2, z$most_influential),
                      sprintf("all data %.3f; |t|>2 in %.0f%% of drops; most influential %s", l$all_data, 100 * l$share_abs_t_over_2, l$most_influential))),
  data.frame(test = "Taiwan transfer, contact industries", statistic = sprintf("RMSE ratio vs no change %.3f; vs stringency only %.3f", tr_tab$ratio_two_vs_no_change[2], tr_tab$ratio_two_vs_stringency[2]),
             p = NA, verdict = ifelse(tr_tab$ratio_two_vs_no_change[2] < 1, "transfers", "does not transfer"),
             note = sprintf("Apr 2021-Dec 2022 change vs Feb-Mar 2021; correlation %.2f", tr_tab$cor_two_driver[2])),
  data.frame(test = "Taiwan refit, record cases contact", statistic = sprintf("%.3f (se %.3f) vs Korea %.3f", coef_cmp$est[4], coef_cmp$se[4], coef_cmp$est[2]),
             p = 2 * pt(-abs(coef_cmp$t[4]), length(unique(tw$month)) - 1), verdict = lab(2 * pt(-abs(coef_cmp$t[4]), length(unique(tw$month)) - 1)),
             note = sprintf("stringency contact Taiwan %.3f (se %.3f) vs Korea %.3f", coef_cmp$est[3], coef_cmp$se[3], coef_cmp$est[1])),
  data.frame(test = c("N4 CPI-deflated", "N2 CPI-deflated"), statistic = sprintf("F = %.2f", c(cpi_t$N4_real$F, cpi_t$N2_real$F)),
             p = c(cpi_t$N4_real$p, cpi_t$N2_real$p), verdict = lab(c(cpi_t$N4_real$p, cpi_t$N2_real$p)),
             note = sprintf("nominal p %.3g", c(cpi_t$N4_nominal$p, cpi_t$N2_nominal$p))))
write.csv(summary_tab, file.path(out, "round3_followups_summary.csv"), row.names = FALSE)
print(summary_tab, right = FALSE)
