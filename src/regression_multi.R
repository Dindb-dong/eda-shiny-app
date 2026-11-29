# Round 3: multi-variable model on the province panel (pre-registered in
# results/regression/prereg_round3.csv, committed before this script was first run).
# Run from the repository root: Rscript src/regression_multi.R
source("src/multi_panel.R")
source("src/covid_data.R")
set.seed(20203)
out <- "results/regression"
B <- as.integer(Sys.getenv("B", "999"))

# 1. Extra regressors ------------------------------------------------------------------------
d <- prov_panel
# Zone distancing level; national-scheme months (no zone level) carry no zone deviation.
lv <- read_distancing_levels()
lv$month <- as.integer(format(as.Date(paste0((lv$month_id - 1) %/% 12, "-", (lv$month_id - 1) %% 12 + 1, "-01")), "%Y%m"))
cap <- lv$level[lv$capital_area == "capital"][match(d$month, lv$month[lv$capital_area == "capital"])]
non <- lv$level[lv$capital_area == "non_capital"][match(d$month, lv$month[lv$capital_area == "non_capital"])]
d$zone_level <- ifelse(d$capital == 1, cap, non)
d$zone_level[is.na(d$zone_level)] <- 0

# Province traits fixed at 2019 (centred across the 16 provinces).
s19 <- ps[ps$month %/% 100 == 2019 & ps$unit_code != "national", ]
tot <- tapply(s19$amount_local, s19$unit_code, sum)
csh <- tapply(s19$amount_local * (s19$category %in% contact), s19$unit_code, sum) / tot
tour_amt <- tapply(s19$amount_local * (s19$category %in% c("mobility", "health_education_leisure")), s19$unit_code, sum)
tour <- log((tour_amt / tot) / (sum(tour_amt) / sum(tot)))
kc <- read.csv(Sys.getenv("CONST", "data/regressors/province_constants_2019.csv"))
kc <- kc[kc$unit_code != "KR-50", ]  # Sejong merged into South Chungcheong below
sej <- read.csv(Sys.getenv("CONST", "data/regressors/province_constants_2019.csv"))
sej <- sej[sej$unit_code == "KR-50", ]
i44 <- kc$unit_code == "KR-44"
old_pop <- kc$population_2019[i44]
kc$elderly_share_2019[i44] <- (kc$elderly_share_2019[i44] * old_pop + sej$elderly_share_2019 * sej$population_2019) /
  (old_pop + sej$population_2019)
kc$population_2019[i44] <- old_pop + sej$population_2019
kc$area_km2[i44] <- kc$area_km2[i44] + sej$area_km2
kc <- kc[match(names(tot), kc$unit_code), ]
stopifnot(!anyNA(kc$population_2019), !anyNA(kc$elderly_share_2019), !anyNA(kc$area_km2))
pcap <- tot / kc$population_2019
rint <- log((sum(tot) / sum(kc$population_2019)) / pcap)
traits <- data.frame(unit_code = names(tot), cshare = csh, tour = tour, rint = rint,
                     elderly = kc$elderly_share_2019 / 100, ldens = log(kc$population_2019 / kc$area_km2))
for (v in names(traits)[-1]) traits[[v]] <- traits[[v]] - mean(traits[[v]])
write.csv(traits, file.path(out, "round3_province_traits.csv"), row.names = FALSE)
d <- merge(d, traits, by = "unit_code")
d <- d[order(d$unit_code, d$category, d$month), ]

# 2. Design blocks (prereg) ------------------------------------------------------------------
blocks_p <- list(
  P0 = c("zone_level", "zone_level:ct"),
  P1 = c("lc_p", "lc_p:ct"),
  P2 = c("rain_anom", "rain_anom:ct", "t_anom", "t_anom:ct"),
  P3 = c("rain_anom:s", "rain_anom:s:ct"),
  X1 = c("s:cshare", "s:cshare:ct"),
  X2 = c("s:elderly", "s:elderly:ct", "s:ldens", "s:ldens:ct"),
  X3 = c("relief:rint", "relief:rint:ct"),
  X4 = c("travel:tour", "travel:tour:ct"))
term_value <- function(d, term) Reduce(`*`, lapply(strsplit(term, ":")[[1]], function(v) d[[v]]))
design <- function(d, terms) { X <- sapply(terms, function(t) term_value(d, t)); colnames(X) <- terms; X }

# Two-way fixed effects within industry (province x industry, industry x month): balanced, so
# exact by double demeaning.
twfe <- function(x, d) {
  x - ave(x, d$unit_code, d$category) - ave(x, d$category, d$month) + ave(x, d$category)
}
n_fe <- 16 * 7 + 7 * 36 - 7

cr1 <- function(X, u, cl, k_extra = 0) {
  bread <- solve(crossprod(X)); meat <- crossprod(rowsum(X * u, cl))
  G <- length(unique(cl)); n <- nrow(X); k <- ncol(X) + k_extra
  G / (G - 1) * (n - 1) / (n - k) * bread %*% meat %*% bread
}
ols <- function(y, X) { q <- qr(X); b <- qr.coef(q, y); list(b = b, u = drop(y - X %*% b)) }
wald <- function(b, V, idx) drop(t(b[idx]) %*% solve(V[idx, idx]) %*% b[idx])

webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
block_test <- function(d, inc_terms, blk_terms, w = NULL) {
  y <- twfe(d$gap, d)
  Xr <- apply(design(d, inc_terms), 2, twfe, d = d)
  Xb <- apply(design(d, blk_terms), 2, twfe, d = d)
  X <- cbind(Xr, Xb); colnames(X) <- c(inc_terms, blk_terms)
  f <- ols(y, X); idx <- ncol(Xr) + seq_along(blk_terms)
  Vm <- cr1(X, f$u, d$month, n_fe); Vp <- cr1(X, f$u, d$unit_code, n_fe)
  Fm <- wald(f$b, Vm, idx) / length(idx)
  p_month <- pf(Fm, length(idx), 35, lower.tail = FALSE)
  Wp <- wald(f$b, Vp, idx)
  r <- ols(y, Xr); fitted_r <- y - r$u
  provs <- unique(d$unit_code); pid <- match(d$unit_code, provs)
  Wstar <- replicate(B, {
    ys <- fitted_r + r$u * sample(webb, length(provs), TRUE)[pid]
    fs <- ols(ys, X)
    wald(fs$b, cr1(X, fs$u, d$unit_code, n_fe), idx)
  })
  p_wild <- mean(Wstar >= Wp)
  se <- sqrt(diag(Vm))[idx]; se_p <- sqrt(diag(Vp))[idx]
  list(coef = data.frame(term = blk_terms, estimate = f$b[idx], se_month = se, se_province = se_p,
                         row.names = NULL),
       p_month = p_month, p_wild = p_wild, p = max(p_month, p_wild))
}

inc <- blocks_p$P0
tests_p <- lapply(names(blocks_p)[-1], function(k) { t <- block_test(d, inc, blocks_p[[k]]); t$block <- k; t })
names(tests_p) <- names(blocks_p)[-1]

# 3. National tier ---------------------------------------------------------------------------
# 3. National tier (36 months x 7 industries, industry FE, CR1 by month) ---------------------
nat <- ps[ps$unit_code == "national" & ps$month >= 202001, c("category", "month", "gap")]
nat <- merge(nat, nat_x, by = "month")
nat$ct <- as.integer(nat$category %in% contact)
ox <- read.csv("data/regressors/oxcgrt_subindicators_monthly.csv"); ox <- ox[ox$country_code == "KOR", ]
om <- function(v) ox[[v]][match(nat$month, ox$month)]
nat$venue <- (om("C2") / 3 + om("C3") / 2 + om("C4") / 4) / 3
nat$move <- (om("C5") / 2 + om("C6") / 3 + om("C7") / 2) / 3
cdk <- read.csv("data/covid_daily.csv"); cdk <- cdk[cdk$country_code == "KOR", ]
cdk$month <- as.integer(format(as.Date(cdk$date), "%Y%m"))
mc <- aggregate(jhu_new_confirmed ~ month, cdk, function(x) sum(x, na.rm = TRUE), na.action = na.pass)
mc$cases <- pmax(mc$jhu_new_confirmed, 1)
mc$prevmax <- c(1, cummax(mc$cases)[-nrow(mc)])
mc$novelty <- pmax(0, log(mc$cases) - log(mc$prevmax))
nat$novelty <- mc$novelty[match(nat$month, mc$month)]; nat$novelty[is.na(nat$novelty)] <- 0
fr <- read.csv("data/regressors/fred_markets_monthly.csv")
chg3 <- function(n) { v <- fr[fr$name == n, ]; v <- v[order(v$month), ]
  setNames(c(rep(NA, 3), diff(log(v$value), lag = 3)), v$month) }
lag1 <- function(m) { id <- (m %/% 100) * 12 + m %% 100 - 2; (id %/% 12) * 100 + id %% 12 + 1 }
nat$dkospi <- chg3("kospi")[as.character(lag1(nat$month))]
nat$dkrw <- chg3("krw_usd")[as.character(lag1(nat$month))]
nat <- nat[order(nat$category, nat$month), ]
blocks_n <- list(N0 = c("s", "s:ct"), N1 = c("venue", "venue:ct", "move", "move:ct"),
                 N2 = c("novelty", "novelty:ct"), N3 = c("vax_full:ct", "s:t_years:ct"),
                 N4 = c("dkospi", "dkrw"))
nat_design <- function(d, terms) cbind(model.matrix(~ 0 + category, d), design(d, terms))
nat_test <- function(blk) {
  X <- nat_design(nat, c(blocks_n$N0, blk)); f <- ols(nat$gap, X)
  V <- cr1(X, f$u, nat$month); idx <- ncol(X) - length(blk) + seq_along(blk)
  p <- pf(wald(f$b, V, idx) / length(idx), length(idx), 35, lower.tail = FALSE)
  list(coef = data.frame(term = blk, estimate = f$b[idx], se_month = sqrt(diag(V))[idx], se_province = NA,
                         row.names = NULL), p_month = p, p_wild = NA, p = p)
}
tests_n <- lapply(names(blocks_n)[-1], function(k) { t <- nat_test(blocks_n[[k]]); t$block <- k; t })
names(tests_n) <- names(blocks_n)[-1]

# 4. Holm across the 11 pre-registered block tests --------------------------------------------
tests <- c(tests_p, tests_n)
block_tab <- data.frame(block = names(tests), p_month = sapply(tests, `[[`, "p_month"),
                        p_wild_province = sapply(tests, `[[`, "p_wild"), p = sapply(tests, `[[`, "p"))
block_tab$p_holm <- p.adjust(block_tab$p, "holm")
coef_tab <- do.call(rbind, lapply(tests, function(t) cbind(block = t$block, t$coef)))

# 5. Global joint test: all province blocks together, permutation placebo -------------------
all_terms <- unlist(blocks_p[-1])
global_stat <- function(dd) {
  y <- twfe(dd$gap, dd)
  X <- apply(design(dd, c(inc, all_terms)), 2, twfe, d = dd)
  f <- ols(y, X); idx <- length(inc) + seq_along(all_terms)
  wald(f$b, cr1(X, f$u, dd$month, n_fe), idx)
}
obs_global <- global_stat(d)
provs <- sort(unique(d$unit_code))
pv_cols <- c("lc_p", "cshare", "tour", "rint", "elderly", "ldens")
wx_key <- paste(wx$unit_code, wx$month)
perm_global <- replicate(B, {
  dd <- d
  map <- setNames(sample(provs), provs)              # province labels permuted, series intact
  src <- match(paste(map[dd$unit_code], dd$category, dd$month), paste(d$unit_code, d$category, d$month))
  dd[pv_cols] <- d[src, pv_cols]
  yrs <- 2014:2022                                    # weather: same calendar month, another year
  py <- sapply(dd$month %/% 100, function(y) sample(setdiff(yrs, y), 1))
  key <- paste(dd$unit_code, py * 100 + dd$season)
  dd$rain_anom <- wx$rain_anom[match(key, wx_key)]; dd$t_anom <- wx$t_anom[match(key, wx_key)]
  global_stat(dd)
})
global <- data.frame(test = "all province and exposure blocks jointly zero",
                     terms = length(all_terms), wald = obs_global,
                     p_permutation = mean(perm_global >= obs_global),
                     p_month_F = pf(obs_global / length(all_terms), length(all_terms), 35, lower.tail = FALSE))

# 6. Full equation and robustness --------------------------------------------------------------
full_fit <- function(dd, terms = c(inc, all_terms)) {
  y <- twfe(dd$gap, dd); X <- apply(design(dd, terms), 2, twfe, d = dd)
  f <- ols(y, X); V <- cr1(X, f$u, dd$month, n_fe)
  data.frame(term = terms, estimate = f$b, se_month = sqrt(diag(V)),
             within_r2 = 1 - sum(f$u^2) / sum(y^2), row.names = NULL)
}
full <- full_fit(d)
rob <- rbind(cbind(sample = "main", full),
             cbind(sample = "without Jeju and Incheon mobility",
                   full_fit(d[!(d$unit_code %in% c("KR-49", "KR-28") & d$category == "mobility"), ])),
             cbind(sample = "without Seoul and Gyeonggi", full_fit(d[!d$unit_code %in% c("KR-11", "KR-41"), ])))
# Placebo on the incumbent-only fit for comparison of within R2.
inc_r2 <- full_fit(d, inc)$within_r2[1]

# 7. Backtests -------------------------------------------------------------------------------
origins <- c(202101, 202104, 202107, 202110, 202201, 202204, 202207)
add_months <- function(m, k) { id <- (m %/% 100) * 12 + m %% 100 - 1 + k; (id %/% 12) * 100 + id %% 12 + 1 }
rmse <- function(e) sqrt(mean(e^2))
# B3: province cross-section. Target = gap minus its industry-month mean.
dev <- function(x, dd) x - ave(x, dd$category, dd$month)
b3_predict <- function(train, test, terms) {
  y <- twfe(train$gap, train)
  b <- if (length(terms)) ols(y, apply(design(train, terms), 2, twfe, d = train))$b else numeric(0)
  xb <- function(dd) if (length(terms)) drop(design(dd, terms) %*% b) else 0
  resid_tr <- dev(train$gap, train) - dev(xb(train), train)
  alpha <- tapply(resid_tr, paste(train$unit_code, train$category), mean)
  alpha[paste(test$unit_code, test$category)] + dev(xb(test), test)
}
b3_models <- c(list(fe_only = character(0), incumbent = inc), lapply(blocks_p[-1], function(b) c(inc, b)),
               list(full = c(inc, all_terms)))
b3 <- do.call(rbind, lapply(origins, function(o) {
  tr <- d[d$month < o, ]; te <- d[d$month >= o & d$month < add_months(o, 6), ]
  y <- dev(te$gap, te)
  data.frame(origin = o, model = names(b3_models), rmse = sapply(b3_models, function(m) rmse(y - b3_predict(tr, te, m))),
             zero = rmse(y), row.names = NULL)
}))
# B1: national level.
nat_models <- c(list(incumbent = blocks_n$N0), lapply(blocks_n[-1], function(b) c(blocks_n$N0, b)))
b1 <- do.call(rbind, lapply(origins, function(o) {
  tr <- nat[nat$month < o, ]; te <- nat[nat$month >= o & nat$month < add_months(o, 6), ]
  last3 <- tapply(tr$gap[tr$month >= add_months(o, -3)], tr$category[tr$month >= add_months(o, -3)], mean)
  r <- sapply(nat_models, function(m) {
    ok <- complete.cases(design(tr, m)); f <- ols(tr$gap[ok], nat_design(tr[ok, ], m))
    f$b[is.na(f$b)] <- 0  # aliased early (e.g. no vaccination before 2021)
    rmse(te$gap - drop(nat_design(te, m) %*% f$b))
  })
  data.frame(origin = o, model = c(names(nat_models), "persistence_3m"),
             rmse = c(r, rmse(te$gap - last3[te$category])), row.names = NULL)
}))
improves <- function(bt, ch, inc_name = "incumbent") {
  a <- bt[bt$model == ch, ]; b <- bt[bt$model == inc_name, ]
  pooled <- function(x) sqrt(mean(x$rmse^2))
  data.frame(challenger = ch, incumbent = inc_name, rmse_ratio = pooled(a) / pooled(b),
             origin_wins = sum(a$rmse < b$rmse), pass = pooled(a) <= 0.95 * pooled(b) && sum(a$rmse < b$rmse) >= 5)
}
imp_b3 <- do.call(rbind, lapply(setdiff(names(b3_models), c("fe_only", "incumbent")), function(m) improves(b3, m)))
imp_b1 <- do.call(rbind, c(lapply(names(blocks_n)[-1], function(m) improves(b1, m)),
                           list(improves(b1, "incumbent", "persistence_3m"))))

# 8. Labels (prereg section 2.6) -------------------------------------------------------------
block_tab$sign_ok <- NA
block_tab$backtest_pass <- c(imp_b3$pass[match(names(tests_p), imp_b3$challenger)],
                             imp_b1$pass[match(names(tests_n), imp_b1$challenger)])
block_tab$label <- ifelse(block_tab$p_holm >= 0.05, "not supported",
                   ifelse(block_tab$backtest_pass, "confirmed", "jointly significant, not predictive"))

# 9. Elastic net (alpha 0.5) on FE-residualized, standardized terms; zone terms unpenalized.
# Penalty by leave-one-quarter-out CV with the one-SE rule; stability = share of 3-month
# moving-block month resamples in which a term is kept (>= 70% counts as stable).
enet <- function(y, X, lambda, pen, alpha = 0.5, iter = 300) {
  b <- numeric(ncol(X)); r <- y - X %*% b; xx <- colSums(X^2) / nrow(X)
  for (it in seq_len(iter)) {
    old <- b
    for (j in seq_len(ncol(X))) {
      rho <- sum(X[, j] * (r + X[, j] * b[j])) / nrow(X)
      l1 <- lambda * alpha * pen[j]; l2 <- lambda * (1 - alpha) * pen[j]
      bj <- sign(rho) * max(abs(rho) - l1, 0) / (xx[j] + l2)
      r <- r - X[, j] * (bj - b[j]); b[j] <- bj
    }
    if (max(abs(b - old)) < 1e-7) break
  }
  b
}
en_terms <- c(inc, all_terms)
pen <- ifelse(en_terms %in% inc, 0, 1)
en_prep <- function(dd) {
  y <- twfe(dd$gap, dd); X <- apply(design(dd, en_terms), 2, twfe, d = dd)
  list(y = y, X = X, sd = apply(X, 2, sd))
}
ep <- en_prep(d)
Xs <- sweep(ep$X, 2, ep$sd, "/")
lmax <- max(abs(crossprod(Xs[, pen == 1], ep$y)) / nrow(Xs)) / 0.5
lambdas <- lmax * 10^seq(0, -3, length.out = 30)
qtr <- (d$month %/% 100) * 10 + ((d$month %% 100) - 1) %/% 3
cv <- sapply(lambdas, function(l) sapply(unique(qtr), function(q) {
  tr <- qtr != q; b <- enet(ep$y[tr], Xs[tr, ], l, pen)
  mean((ep$y[!tr] - Xs[!tr, ] %*% b)^2)
}))
cvm <- colMeans(cv); cvse <- apply(cv, 2, sd) / sqrt(nrow(cv))
best <- which.min(cvm); l1se <- max(lambdas[cvm <= cvm[best] + cvse[best]])
b_en <- enet(ep$y, Xs, l1se, pen) / ep$sd
mon <- sort(unique(d$month))
nb <- as.integer(Sys.getenv("NB", "200"))
keep <- replicate(nb, {
  starts <- sample(seq_len(length(mon) - 2), 12, TRUE)
  pick <- mon[as.vector(sapply(starts, function(s0) s0 + 0:2))]
  idx <- unlist(lapply(pick, function(m) which(d$month == m)))
  b <- enet(ep$y[idx], Xs[idx, ], l1se, pen)
  b != 0
})
enet_tab <- data.frame(term = en_terms, enet_coef = b_en, stability = rowMeans(keep),
                       lambda_1se = l1se, lambda_min = lambdas[best], cv_mse_min = cvm[best],
                       cv_mse_zone_only = cvm[1], row.names = NULL)
write.csv(enet_tab, file.path(out, "round3_elastic_net.csv"), row.names = FALSE)
print(enet_tab, digits = 3)

write.csv(block_tab, file.path(out, "round3_block_tests.csv"), row.names = FALSE)
write.csv(coef_tab, file.path(out, "round3_block_coefficients.csv"), row.names = FALSE)
write.csv(global, file.path(out, "round3_global_test.csv"), row.names = FALSE)
write.csv(rob, file.path(out, "round3_full_equation.csv"), row.names = FALSE)
write.csv(b3, file.path(out, "round3_backtest_b3.csv"), row.names = FALSE)
write.csv(b1, file.path(out, "round3_backtest_b1.csv"), row.names = FALSE)
write.csv(rbind(cbind(score = "B3 province cross-section", imp_b3), cbind(score = "B1 national", imp_b1)),
          file.path(out, "round3_backtest_rules.csv"), row.names = FALSE)
save(d, nat, traits, blocks_p, blocks_n, full, file = file.path(out, "round3_state.RData"))
cat("incumbent within R2", round(inc_r2, 3), " full within R2", round(full$within_r2[1], 3), "\n")
print(block_tab, digits = 3); print(global, digits = 3); print(imp_b3, digits = 3); print(imp_b1, digits = 3)
print(rob[rob$sample == "main", ], digits = 3)
