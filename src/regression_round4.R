# Round 4: e-commerce versus in-person card spending, as pre-registered in
# results/regression/prereg_round4.csv (committed before this script was run).
# Korea: does e-commerce (ECOS 1200) move with stringency and record-breaking cases, and how much
# of the in-person loss does it recover? Taiwan: replication on within-year seasonal contrasts.
# Needs results/regression/round3_state.RData (src/regression_multi.R).
# Run from the repository root: Rscript src/regression_round4.R   (NB=200 for a quick run)
load("results/regression/round3_state.RData")  # nat carries s and novelty
set.seed(20206)
out <- "results/regression"
NB <- as.integer(Sys.getenv("NB", "2000"))

# Reuse round-3 helpers verbatim (cr1, ols): evaluate only the function definitions.
for (e in parse("src/regression_multi.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.call(e[[3]]) &&
      identical(e[[3]][[1]], as.name("function"))) eval(e, globalenv())

# Driscoll-Kraay: Bartlett-weighted month score sums with the CR1 small-sample factor.
dk <- function(X, u, cl, L = 3) {
  bread <- solve(crossprod(X)); h <- rowsum(X * u, cl)  # rows sorted by month = time order
  S <- crossprod(h)
  for (l in seq_len(L)) {
    G <- crossprod(h[-(1:l), , drop = FALSE], h[1:(nrow(h) - l), , drop = FALSE])
    S <- S + (1 - l / (L + 1)) * (G + t(G))
  }
  g <- nrow(h); n <- nrow(X); k <- ncol(X)
  g / (g - 1) * (n - 1) / (n - k) * bread %*% S %*% bread
}
block_months <- function(mm) {  # moving blocks of 3 months, as in the round-3 follow-ups
  st <- sample(seq_len(length(mm) - 2), ceiling(length(mm) / 3), TRUE)
  mm[as.vector(sapply(st, function(s0) s0 + 0:2))]
}

# 1. Series and baselines ----------------------------------------------------------------------
lny <- read.csv("data/regressors/lunar_new_year.csv")
hd <- as.Date(unlist(lapply(as.Date(lny$lunar_new_year_day), function(d) d + -1:1)), origin = "1970-01-01")
hs <- table(format(hd, "%Y%m")) / 3
sumcat <- function(d, cats, col) {
  d <- d[d$category %in% cats, ]; a <- tapply(d[[col]], d$ym, sum)
  data.frame(month = as.integer(names(a)), amount = as.numeric(a))
}
add_time <- function(g) {
  g$t <- (g$month %/% 100 - 2014) * 12 + g$month %% 100; g$season <- g$month %% 100
  g$lny <- as.numeric(hs[as.character(g$month)]); g$lny[is.na(g$lny)] <- 0; g
}
contact <- c("FD", "CT", "EE", "TR"); noncontact <- c("LG", "DP", "OT")
kr <- read.csv("data/card_comparison/korea_en_on_off.csv")
kser <- add_time(rbind(cbind(series = "EC", sumcat(kr, "EC", "total_amount_krw")),
                       cbind(series = "C", sumcat(kr, contact, "offline_amount_krw")),
                       cbind(series = "N", sumcat(kr, noncontact, "offline_amount_krw"))))
stopifnot(max(kser$month) == 202308, sum(kser$lny[kser$month %/% 100 == 2023]) == 3)
gapset <- function(g, fit_months, quad = FALSE) {
  f <- if (quad) log(amount) ~ t + I(t^2) + factor(season) + lny else log(amount) ~ t + factor(season) + lny
  do.call(rbind, lapply(split(g, g$series), function(x) {
    m <- lm(f, x[x$month %in% fit_months, ]); x$base <- predict(m, x); x$gap <- log(x$amount) - x$base; x
  }))
}
pre_m <- sort(unique(kser$month[kser$month < 202001]))
rx <- unique(nat[c("month", "s", "novelty")]); rx <- rx[order(rx$month), ]
stopifnot(nrow(rx) == 36)
in_window <- function(g) {
  d <- merge(g[g$month >= 202001 & g$month <= 202212, ], rx, by = "month")
  d$y <- d$gap; d[order(d$series, d$month), ]
}

# 2. Stacked model and inference -------------------------------------------------------------
sdesign <- function(d, vars) {
  L <- intersect(c("EC", "C", "N"), d$series)
  X <- do.call(cbind, lapply(L, function(k) { I <- as.numeric(d$series == k); cbind(I, sapply(vars, function(v) I * d[[v]])) }))
  colnames(X) <- unlist(lapply(L, function(k) paste(k, c("int", vars), sep = ":"))); X
}
fit_stack <- function(d, vars) { X <- sdesign(d, vars); f <- ols(d$y, X); b <- setNames(drop(f$b), colnames(X)); list(b = b, u = f$u, X = X) }
infer <- function(d, vars, contrasts, model) {
  f <- fit_stack(d, vars); mm <- sort(unique(d$month)); G <- length(mm); dl <- split(d, d$month)
  V1 <- cr1(f$X, f$u, d$month); V2 <- dk(f$X, f$u, d$month, 3)
  stopifnot(isTRUE(all.equal(dk(f$X, f$u, d$month, 0), V1)))  # DK at lag 0 is CR1
  # A draw with no record-breaking month leaves novelty unidentified (about 1 in 500); redraw it.
  boot <- t(replicate(NB, repeat { b <- fit_stack(do.call(rbind, dl[as.character(block_months(mm))]), vars)$b; if (!anyNA(b)) return(b) }))
  tab <- do.call(rbind, lapply(names(contrasts), function(nm) {
    w <- contrasts[[nm]]; a <- setNames(rep(0, length(f$b)), names(f$b)); a[names(w)] <- w
    est <- sum(a * f$b); se1 <- sqrt(drop(a %*% V1 %*% a)); se2 <- sqrt(drop(a %*% V2 %*% a)); bb <- drop(boot %*% a)
    p1 <- pt(est / se1, G - 1, lower.tail = FALSE); p2 <- pt(est / se2, G - 1, lower.tail = FALSE)
    p3 <- (1 + sum(bb <= 0)) / (NB + 1)
    two <- function(p) min(1, 2 * min(p, 1 - p))
    data.frame(model = model, contrast = nm, estimate = est, se_cr1 = se1, se_dk3 = se2,
               boot_lo5 = unname(quantile(bb, .05)), boot_hi95 = unname(quantile(bb, .95)),
               p_cr1 = p1, p_dk3 = p2, p_boot = p3, p_cons = max(p1, p2, p3),
               p_cons_two = max(two(p1), two(p2), two(p3)), months = G)
  }))
  list(tab = tab, fit = f, boot = boot)
}
ctr <- list(EC_s = c("EC:s" = 1), C_s = c("C:s" = 1), N_s = c("N:s" = 1),
            EC_minus_C_s = c("EC:s" = 1, "C:s" = -1),
            EC_novelty = c("EC:novelty" = 1), C_novelty = c("C:novelty" = 1), N_novelty = c("N:novelty" = 1),
            EC_minus_C_novelty = c("EC:novelty" = 1, "C:novelty" = -1))
kg <- gapset(kser, pre_m)
dmain <- in_window(kg)
main <- infer(dmain, c("s", "novelty"), ctr, "main")
dropq <- infer(dmain[dmain$month > 202003, ], c("s", "novelty"), ctr, "without 2020-01..03")
kg17 <- gapset(kser, pre_m[pre_m >= 201701])
g3 <- infer(in_window(kg17), c("s", "novelty"), ctr, "G3 baseline 2017-2019")
quad <- infer(in_window(gapset(kser, pre_m, quad = TRUE)), c("s", "novelty"), ctr, "quadratic pre-trend (seen)")
# G2: first differences within 2020-01..2022-12, EC and C stacked.
fd <- do.call(rbind, lapply(split(dmain[dmain$series %in% c("EC", "C"), ], dmain$series[dmain$series %in% c("EC", "C")]), function(x) {
  x <- x[order(x$month), ]
  data.frame(series = x$series[-1], month = x$month[-1], y = diff(x$gap), ds = diff(x$s), dnovelty = diff(x$novelty))
}))
g2 <- infer(fd, c("ds", "dnovelty"), list(EC_ds = c("EC:ds" = 1), C_ds = c("C:ds" = 1), EC_minus_C_ds = c("EC:ds" = 1, "C:ds" = -1),
                                          EC_dnovelty = c("EC:dnovelty" = 1)), "G2 first differences")
coefs <- rbind(main$tab, dropq$tab, g3$tab, quad$tab, g2$tab)
coefs$pct_per_10pt <- ifelse(grepl("_s$|_ds$", coefs$contrast), 100 * (exp(.1 * coefs$estimate) - 1), NA)
coefs$pct_per_doubling <- ifelse(grepl("novelty", coefs$contrast), 100 * (exp(log(2) * coefs$estimate) - 1), NA)
write.csv(coefs, file.path(out, "round4_korea_coefficients.csv"), row.names = FALSE)
cf <- function(model, contrast, col = "estimate") coefs[coefs$model == model & coefs$contrast == contrast, col]

# G1: placebo in time. Lay the actual (s, novelty) path onto 36-month pre-COVID windows.
plac <- do.call(rbind, lapply(1:37, function(i) {
  win <- pre_m[i:(i + 35)]; g <- gapset(kser[kser$series %in% c("EC", "C"), ], setdiff(pre_m, win))
  d <- g[g$month %in% win, ]; d$s <- rx$s[match(d$month, win)]; d$novelty <- rx$novelty[match(d$month, win)]; d$y <- d$gap
  b <- fit_stack(d, c("s", "novelty"))$b
  data.frame(start = win[1], end = win[36], EC_s = b[["EC:s"]], EC_minus_C_s = b[["EC:s"]] - b[["C:s"]],
             kind = ifelse(i == 37, "pure extrapolation forward", ifelse(i == 1, "pure extrapolation backward", "interior")),
             january_aligned = win[1] %% 100 == 1)
}))
act <- c(EC_s = cf("main", "EC_s"), EC_minus_C_s = cf("main", "EC_minus_C_s"))
p_plac <- sapply(names(act), function(k) (1 + sum(plac[[k]] >= act[[k]])) / 38)
write.csv(rbind(plac, data.frame(start = NA, end = NA, EC_s = act[["EC_s"]], EC_minus_C_s = act[["EC_minus_C_s"]], kind = "actual 2020-2022", january_aligned = NA)),
          file.path(out, "round4_placebo.csv"), row.names = FALSE)

# Labels (fixed in the pre-registration).
pass <- function(model, contrast) cf(model, contrast) > 0 && cf(model, contrast, "p_cons") < 0.05
K1 <- pass("main", "EC_s"); K2 <- pass("main", "EC_minus_C_s")
K3 <- pass("main", "EC_minus_C_novelty") && cf("without 2020-01..03", "EC_minus_C_novelty") > 0
G1 <- p_plac <= 0.10
G2 <- c(K1 = cf("G2 first differences", "EC_ds") >= 0, K2 = pass("G2 first differences", "EC_minus_C_ds"))
G3 <- c(K1 = cf("G3 baseline 2017-2019", "EC_s") > 0,
        K2 = cf("G3 baseline 2017-2019", "EC_minus_C_s") > 0 && cf("G3 baseline 2017-2019", "EC_minus_C_s", "p_cons") < 0.05)
lab_ins_s <- if (K2 && G1[["EC_minus_C_s"]] && G2[["K2"]] && G3[["K2"]]) "insulated from restrictions" else "insulated in sample, fragile"
lab_sub <- if (K1 && G1[["EC_s"]] && cf("G2 first differences", "EC_ds") > 0 && G3[["K1"]]) "rises with restrictions (substitution)" else "positive but baseline-dependent, not established"
lab_ins_n <- if (K3) "insulated from record-case signals" else "not established"

# 3. Substitution accounting -------------------------------------------------------------------
lv19 <- tapply(kser$amount[kser$month %/% 100 == 2019], kser$series[kser$month %/% 100 == 2019], mean)
acc_fun <- function(b) {
  per10 <- sapply(c("EC", "C", "N"), function(k) lv19[[k]] * (exp(.1 * b[[paste0(k, ":s")]]) - 1))
  eff <- sapply(c("EC", "C", "N"), function(k) { m <- dmain[dmain$series == k, ]; sum(exp(m$base) * (exp(b[[paste0(k, ":s")]] * m$s) - 1)) })
  c(R10 = per10[["EC"]] / -per10[["C"]], R_cum = eff[["EC"]] / -eff[["C"]],
    EC_per10_trn = per10[["EC"]] / 1e12, C_per10_trn = per10[["C"]] / 1e12, N_per10_trn = per10[["N"]] / 1e12,
    net_per10_trn = sum(per10) / 1e12, EC_cum_trn = eff[["EC"]] / 1e12, C_cum_trn = eff[["C"]] / 1e12,
    N_cum_trn = eff[["N"]] / 1e12, net_cum_trn = sum(eff) / 1e12)
}
acc <- acc_fun(main$fit$b); acc_b <- t(apply(main$boot, 1, acc_fun))
acc_tab <- data.frame(quantity = names(acc), estimate = acc, lo5 = apply(acc_b, 2, quantile, .05),
                      hi95 = apply(acc_b, 2, quantile, .95), row.names = NULL)
offset_label <- function(lo, hi) if (lo > 0 && hi < 1) "partial offset" else if (lo <= 0) "no offset detected" else "possibly full"
mf <- function(g, label) {
  m <- g[g$month >= 202001 & g$month <= 202212, ]
  data.frame(quantity = paste0("model-free actual - baseline, ", tapply(m$series, m$series, `[`, 1), " (", label, ")"),
             estimate = as.numeric(tapply(m$amount - exp(m$base), m$series, sum)) / 1e12, lo5 = NA, hi95 = NA)
}
ue <- main$fit$u[dmain$series == "EC"]; uc <- main$fit$u[dmain$series == "C"]  # dmain is ordered series, month
mm <- sort(unique(dmain$month))
rc_b <- replicate(NB, { i <- match(block_months(mm), mm); cor(ue[i], uc[i]) })
acc_tab <- rbind(acc_tab, mf(kg, "linear"), mf(kg17, "2017-2019"),
                 data.frame(quantity = "residual correlation EC vs C", estimate = cor(ue, uc),
                            lo5 = quantile(rc_b, .05), hi95 = quantile(rc_b, .95), row.names = NULL))

# 4. Taiwan: within-year seasonal contrasts ---------------------------------------------------
tw <- read.csv("data/card_comparison/taiwan_all_en_on_off.csv")
cats7 <- c(contact, noncontact)
yrs_pl <- c(2014:2019, 2023:2026)
fA <- function(v, m, Y) mean(v[m %in% (Y * 100 + 5:7)]) - mean(v[m %in% (Y * 100 + 3:4)])
fB <- function(v, m, Y) mean(v[m %in% (Y * 100 + 4:5)]) - v[m == Y * 100 + 3]
ctest <- function(v, m, type) {
  f <- if (type == "A") fA else fB; Y <- if (type == "A") 2021 else 2022
  pl <- sapply(yrs_pl, function(y) f(v, m, y)); tr <- f(v, m, Y)
  list(treated = tr, placebo = setNames(pl, yrs_pl), effect = tr - mean(pl), se = sd(pl) * sqrt(1 + 1 / 10))
}
tser <- function(cats, col) sumcat(tw, cats, col)
logit_share <- function(cat) { on <- tser(cat, "online_amount_ntd"); off <- tser(cat, "offline_amount_ntd"); data.frame(month = on$month, amount = qlogis(on$amount / (on$amount + off$amount))) }
tw_series <- c(
  setNames(lapply(cats7, function(k) { x <- tser(k, "online_amount_ntd"); x$amount <- log(x$amount); x }), paste0("online ", cats7)),
  setNames(lapply(cats7, function(k) { x <- tser(k, "offline_amount_ntd"); x$amount <- log(x$amount); x }), paste0("offline ", cats7)),
  setNames(lapply(cats7, logit_share), paste0("logit online share ", cats7)),
  list("offline contact (FD+CT+EE+TR)" = transform(tser(contact, "offline_amount_ntd"), amount = log(amount)),
       "online excluding OT" = transform(tser(setdiff(cats7, "OT"), "online_amount_ntd"), amount = log(amount)),
       "online total" = transform(tser(cats7, "online_amount_ntd"), amount = log(amount)),
       "offline total" = transform(tser(cats7, "offline_amount_ntd"), amount = log(amount))))
tw_ct <- lapply(tw_series, function(x) list(A = ctest(x$amount, x$month, "A"), B = ctest(x$amount, x$month, "B")))
contr_long <- do.call(rbind, lapply(names(tw_ct), function(nm) do.call(rbind, lapply(c("A", "B"), function(ty) {
  r <- tw_ct[[nm]][[ty]]
  data.frame(series = nm, contrast = ifelse(ty == "A", "A: May-Jul minus Mar-Apr", "B: Apr-May minus Mar"),
             year = c(ifelse(ty == "A", 2021, 2022), yrs_pl), role = c("treated", rep("placebo", 10)),
             value = c(r$treated, r$placebo))
}))))
write.csv(contr_long, file.path(out, "round4_taiwan_contrasts.csv"), row.names = FALSE)
eff_row <- function(nm, ty, id = NA, side = "two") {
  r <- tw_ct[[nm]][[ty]]; tt <- r$effect / r$se
  p <- switch(side, greater = pt(tt, 9, lower.tail = FALSE), less = pt(tt, 9), two = 2 * pt(-abs(tt), 9))
  data.frame(id = id, series = nm, contrast = ifelse(ty == "A", "A_2021 (Level 3 alert)", "B_2022 (record cases)"),
             effect = r$effect, se = r$se, t = tt, p = p, side = side)
}
T0 <- eff_row("offline contact (FD+CT+EE+TR)", "A", "T0", "less")
T1 <- eff_row("online FD", "A", "T1", "greater")
T2 <- eff_row("online excluding OT", "A", "T2", "greater")
a3 <- tw_ct[["logit online share FD"]]$A; b3 <- tw_ct[["logit online share FD"]]$B
se3 <- sqrt(a3$se^2 + b3$se^2)
T3 <- data.frame(id = "T3", series = "logit online share FD", contrast = "A_2021 effect minus B_2022 effect",
                 effect = a3$effect - b3$effect, se = se3, t = (a3$effect - b3$effect) / se3,
                 p = pt((a3$effect - b3$effect) / se3, 9, lower.tail = FALSE), side = "greater")
tt <- rbind(T0, T1, T2, T3)
tt$p_holm <- c(NA, p.adjust(tt$p[2:4], "holm"))
tt$pass <- c(T0$effect < 0 && T0$p < 0.05, tt$effect[2:4] > 0 & tt$p_holm[2:4] < 0.05)
grid <- do.call(rbind, lapply(grep("^(online|offline|logit online share) [A-Z]{2}$", names(tw_ct), value = TRUE), function(nm)
  rbind(eff_row(nm, "A"), eff_row(nm, "B"))))
grid$id <- "TW_GRID"; grid$p_holm <- NA; grid$pass <- NA
grid$prestated_sign <- ifelse(grid$contrast == "A_2021 (Level 3 alert)" & grepl("^online ", grid$series),
                              c(FD = "+", CT = "+", DP = "+", TR = "-", EE = "none", LG = "none", OT = "none")[sub("online ", "", grid$series)], NA)
tt$prestated_sign <- c("-", "+", "+", "+")
write.csv(rbind(tt, grid), file.path(out, "round4_taiwan_tests.csv"), row.names = FALSE)
T0_ok <- tt$pass[1]
lab_tw <- if (!T0_ok) "uninterpretable (manipulation check failed)" else if (sum(tt$pass[2:4]) >= 2) "replicated in Taiwan" else "not replicated in Taiwan"

# Taiwan seen: gap regression with a break dummy.
cd <- read.csv("data/covid_daily.csv"); cd <- cd[cd$country_code == "TWN", ]
cd$month <- as.integer(format(as.Date(cd$date), "%Y%m"))
tm <- aggregate(cbind(cases = jhu_new_confirmed) ~ month, cd, function(x) sum(x, na.rm = TRUE), na.action = na.pass)
tm$cases <- pmax(tm$cases, 1); tm$novelty <- pmax(0, log(tm$cases) - log(c(1, cummax(tm$cases)[-nrow(tm)])))
tm$s <- tapply(cd$owid_stringency_index, cd$month, mean, na.rm = TRUE)[as.character(tm$month)] / 100
tw_seen <- do.call(rbind, lapply(c("online total", "online excluding OT"), function(nm) {
  cats <- if (nm == "online total") cats7 else setdiff(cats7, "OT")
  g <- add_time(cbind(series = nm, tser(cats, "online_amount_ntd"))); g <- gapset(g, pre_m)
  d <- merge(g[g$month >= 202001 & g$month <= 202212, ], tm[c("month", "s", "novelty")], by = "month")
  d$brk <- as.numeric(d$month >= 202102)
  X <- cbind(1, d$s, d$novelty, d$brk); f <- ols(d$gap, X); se <- sqrt(diag(dk(X, f$u, d$month, 3)))
  data.frame(series = nm, term = c("s", "novelty", "brk"), estimate = f$b[2:4], se_dk3 = se[2:4], t = f$b[2:4] / se[2:4],
             pct = c(100 * (exp(.1 * f$b[2]) - 1), 100 * (exp(log(2) * f$b[3]) - 1), NA), row.names = NULL)
}))

# Taiwan substitution: online change per offline change at the alert, by category.
lvl <- function(cat, col) mean(tser(cat, col)$amount[tser(cat, col)$month %in% 202103:202104])
tw_acc <- do.call(rbind, lapply(c(as.list(cats7), list(setdiff(cats7, "OT"))), function(k) {
  nm <- if (length(k) == 1) k else "six excluding OT"
  on <- tw_series[[if (length(k) == 1) paste0("online ", k) else "online excluding OT"]]
  off <- if (length(k) == 1) tw_series[[paste0("offline ", k)]] else transform(tser(k, "offline_amount_ntd"), amount = log(amount))
  ca <- ctest(on$amount, on$month, "A"); cb <- ctest(off$amount, off$month, "A")
  r_y <- (lvl(k, "online_amount_ntd") * (exp(ca$treated - ca$placebo) - 1)) / -(lvl(k, "offline_amount_ntd") * (exp(cb$treated - cb$placebo) - 1))
  data.frame(quantity = paste("Taiwan R_c,", nm), estimate = (lvl(k, "online_amount_ntd") * (exp(ca$effect) - 1)) / -(lvl(k, "offline_amount_ntd") * (exp(cb$effect) - 1)),
             lo5 = NA, hi95 = NA, median_single_year = median(r_y), min_single_year = min(r_y), max_single_year = max(r_y))
}))
acc_tab$median_single_year <- NA; acc_tab$min_single_year <- NA; acc_tab$max_single_year <- NA
write.csv(rbind(acc_tab, tw_acc), file.path(out, "round4_accounting.csv"), row.names = FALSE)

# 5. Extensions --------------------------------------------------------------------------------
moea <- read.csv("data/taiwan_retail_indices_monthly.csv")
names(moea)[c(1, 3, 4, 6)] <- c("date", "code", "industry", "index")
e3 <- do.call(rbind, lapply(c("4871", "5611", "473", "4711"), function(k) {
  x <- moea[moea$code == k, ]; m <- as.integer(sub("-", "", x$date)); v <- log(x$index)
  data.frame(extension = "E3 MOEA turnover", series = paste(k, x$industry[1]), statistic = "A_2021 - A_2022 (log index)",
             estimate = fA(v, m, 2021) - fA(v, m, 2022), se = NA, months = length(v))
}))
mob <- read.csv("data/regressors/google_mobility_national_monthly.csv")
mob <- mob[mob$country == "Korea" & mob$place == "residential", c("month", "mean_pct")]
e4 <- do.call(rbind, lapply(c("EC", "C"), function(k) {
  d <- merge(kg[kg$series == k, c("month", "gap")], mob, by = "month"); d <- d[order(d$month), ]
  X <- cbind(1, d$mean_pct / 100); f <- ols(d$gap, X); se <- sqrt(diag(dk(X, f$u, d$month, 3)))[2]
  data.frame(extension = "E4 residential mobility", series = k, statistic = "gap per 1.00 (100 pp) residential mobility; pct per +10 pp",
             estimate = f$b[2], se = se, months = nrow(d), pct_per_10pp = 100 * (exp(.1 * f$b[2]) - 1), t = f$b[2] / se)
}))
e3$pct_per_10pp <- NA; e3$t <- NA
write.csv(rbind(e3, e4), file.path(out, "round4_extensions.csv"), row.names = FALSE)
paths <- merge(kg[kg$month >= 202001, c("series", "month", "amount", "base", "gap")], rx, by = "month", all.x = TRUE)
write.csv(paths[order(paths$series, paths$month), ], file.path(out, "round4_korea_gaps.csv"), row.names = FALSE)

# 6. Summary -----------------------------------------------------------------------------------
pc <- function(model, contrast, unit = "s") sprintf("%+.1f%% %s (90%% boot %+.1f to %+.1f), p_cons %.3g",
  if (unit == "s") 100 * (exp(.1 * cf(model, contrast)) - 1) else 100 * (exp(log(2) * cf(model, contrast)) - 1),
  if (unit == "s") "per 10 pts" else "per doubling",
  if (unit == "s") 100 * (exp(.1 * cf(model, contrast, "boot_lo5")) - 1) else 100 * (exp(log(2) * cf(model, contrast, "boot_lo5")) - 1),
  if (unit == "s") 100 * (exp(.1 * cf(model, contrast, "boot_hi95")) - 1) else 100 * (exp(log(2) * cf(model, contrast, "boot_hi95")) - 1),
  cf(model, contrast, "p_cons"))
yn <- function(x) ifelse(x, "pass", "fail")
a <- function(q, col = "estimate") acc_tab[acc_tab$quantity == q, col]
summ <- data.frame(id = c("K1", "K2", "K3", "K3 without 2020-01..03", "EC novelty (two-sided)", "G1 (K1)", "G1 (K2)", "G2 (K1)", "G2 (K2)", "G3 (K1)", "G3 (K2)",
                          "LABEL restrictions", "LABEL substitution", "LABEL record cases",
                          "T0", "T1", "T2", "T3", "LABEL Taiwan", "ACC R10", "ACC R_cum", "ACC net", "ACC residual correlation"),
  statistic = c(pc("main", "EC_s"), pc("main", "EC_minus_C_s"), pc("main", "EC_minus_C_novelty", "n"), pc("without 2020-01..03", "EC_minus_C_novelty", "n"),
                sprintf("%s; two-sided p_cons %.3g", pc("main", "EC_novelty", "n"), cf("main", "EC_novelty", "p_cons_two")),
                sprintf("placebo p %.3f (actual b %.3f)", p_plac[["EC_s"]], act[["EC_s"]]), sprintf("placebo p %.3f (actual b %.3f)", p_plac[["EC_minus_C_s"]], act[["EC_minus_C_s"]]),
                pc("G2 first differences", "EC_ds"), pc("G2 first differences", "EC_minus_C_ds"),
                pc("G3 baseline 2017-2019", "EC_s"), pc("G3 baseline 2017-2019", "EC_minus_C_s"),
                "", "", "",
                sprintf("effect %+.3f (t %.2f)", tt$effect, tt$t), "",
                sprintf("%.2f (90%% %.2f to %.2f)", a("R10"), a("R10", "lo5"), a("R10", "hi95")),
                sprintf("%.2f (90%% %.2f to %.2f)", a("R_cum"), a("R_cum", "lo5"), a("R_cum", "hi95")),
                sprintf("%.1f trillion KRW over 2020-2022 (90%% %.1f to %.1f)", a("net_cum_trn"), a("net_cum_trn", "lo5"), a("net_cum_trn", "hi95")),
                sprintf("%.2f (90%% %.2f to %.2f)", a("residual correlation EC vs C"), a("residual correlation EC vs C", "lo5"), a("residual correlation EC vs C", "hi95"))),
  p = c(cf("main", "EC_s", "p_cons"), cf("main", "EC_minus_C_s", "p_cons"), cf("main", "EC_minus_C_novelty", "p_cons"), cf("without 2020-01..03", "EC_minus_C_novelty", "p_cons"),
        cf("main", "EC_novelty", "p_cons_two"), p_plac[["EC_s"]], p_plac[["EC_minus_C_s"]],
        cf("G2 first differences", "EC_ds", "p_cons"), cf("G2 first differences", "EC_minus_C_ds", "p_cons"),
        cf("G3 baseline 2017-2019", "EC_s", "p_cons"), cf("G3 baseline 2017-2019", "EC_minus_C_s", "p_cons"),
        NA, NA, NA, tt$p[1], tt$p_holm[2:4], NA, NA, NA, NA, NA),
  verdict = c(yn(K1), yn(K2), yn(K3), ifelse(cf("without 2020-01..03", "EC_minus_C_novelty") > 0, "same sign", "sign flips"), "no directional claim",
              yn(G1[["EC_s"]]), yn(G1[["EC_minus_C_s"]]), yn(G2[["K1"]]), yn(G2[["K2"]]), yn(G3[["K1"]]), yn(G3[["K2"]]),
              lab_ins_s, lab_sub, lab_ins_n, yn(tt$pass), lab_tw,
              "seen", offset_label(a("R_cum", "lo5"), a("R_cum", "hi95")), "descriptive", ifelse(a("residual correlation EC vs C", "hi95") < 0, "negative", "not negative")),
  note = c("restated (seen before pre-registration)", "restated", "restated", "", "sign flipped in the exploratory pass",
           "37 pre-COVID windows", "37 pre-COVID windows", "point estimate >= 0", "p_cons < 0.05", "same sign", "same sign and p_cons < 0.05",
           "", "", "", "manipulation check", "Holm across T1-T3", "Holm across T1-T3", "Holm across T1-T3", "T0 and >= 2 of T1-T3",
           "2019 levels", "fitted baseline levels, 2020-2022", "EC + C + N", "main-model residuals"))
write.csv(summ, file.path(out, "round4_summary.csv"), row.names = FALSE)
write.csv(tw_seen, file.path(out, "round4_taiwan_seen_gap.csv"), row.names = FALSE)
print(summ[c("id", "statistic", "verdict")], right = FALSE)
