# Round 3 follow-up: the two-driver national equation (stringency + record-breaking cases),
# its month-block bootstrap bands, contribution accounting and epidemic-profile scenarios.
# Needs results/regression/round3_state.RData from src/regression_multi.R.
suppressPackageStartupMessages(library(ggplot2))
load("results/regression/round3_state.RData")
set.seed(20204)
out <- "results/regression"
f2 <- gap ~ 0 + category + s + s:ct + novelty + novelty:ct
m2 <- lm(f2, nat)
m1 <- lm(gap ~ 0 + category + s + s:ct, nat)

# Month-block bootstrap (3-month blocks), 2000 resamples.
mon <- sort(unique(nat$month))
boot <- t(replicate(2000, {
  st <- sample(seq_len(length(mon) - 2), 12, TRUE)
  pick <- mon[as.vector(sapply(st, function(s0) s0 + 0:2))]
  dd <- do.call(rbind, lapply(pick, function(m) nat[nat$month == m, ]))
  coef(lm(f2, dd))[c("s", "s:ct", "novelty", "ct:novelty")]
}))
boot <- boot[complete.cases(boot), ]  # resamples without any record month cannot estimate novelty
band <- function(x) c(est = median(x), lo = quantile(x, .05), hi = quantile(x, .95))
contact_s <- boot[, "s"] + boot[, "s:ct"]; contact_n <- boot[, "novelty"] + boot[, "ct:novelty"]
eq <- data.frame(term = c("stringency, contact (per 10 points)", "record-breaking cases, contact (per doubling above the previous peak)",
                          "stringency, non-contact (per 10 points)", "record-breaking cases, non-contact (per doubling)"),
                 rbind(100 * (exp(band(contact_s) * 0.1) - 1), 100 * (exp(band(contact_n) * log(2)) - 1),
                       100 * (exp(band(boot[, "s"]) * 0.1) - 1), 100 * (exp(band(boot[, "novelty"]) * log(2)) - 1)),
                 check.names = FALSE)
names(eq)[2:4] <- c("pct_mid", "pct_lo5", "pct_hi95")
eq$r2_two_driver <- summary(m2)$r.squared; eq$r2_stringency_only <- summary(m1)$r.squared
write.csv(eq, file.path(out, "round3_equation.csv"), row.names = FALSE)

# Contribution accounting for contact industries (fitted equation, not a causal decomposition).
b <- coef(m2)
ctm <- aggregate(cbind(gap, s, novelty) ~ month, nat[nat$ct == 1, ], mean)
ctm$stringency <- (b["s"] + b["s:ct"]) * ctm$s
ctm$record_cases <- (b["novelty"] + b["ct:novelty"]) * ctm$novelty
ctm$date <- as.Date(paste0(ctm$month, "01"), "%Y%m%d")
write.csv(ctm, file.path(out, "round3_contributions.csv"), row.names = FALSE)
long <- rbind(data.frame(date = ctm$date, part = "Stringency", value = ctm$stringency),
              data.frame(date = ctm$date, part = "Record-breaking cases", value = ctm$record_cases))
p <- ggplot(long, aes(date, 100 * value, fill = part)) + geom_col(width = 25) +
  geom_line(data = ctm, aes(date, 100 * gap), inherit.aes = FALSE) +
  geom_point(data = ctm, aes(date, 100 * gap), inherit.aes = FALSE, size = 1) +
  scale_fill_manual(values = c("Stringency" = "#2a6fdb", "Record-breaking cases" = "#e8833a")) +
  labs(x = NULL, y = "Contact-intensive spending vs baseline (log points x 100)", fill = NULL,
       title = "Two drivers account for contact-intensive spending",
       subtitle = "Bars: fitted contributions; line: actual gap (mean of four contact industries)") +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave(file.path(out, "round3_contributions.png"), p, width = 8, height = 4.5, dpi = 150)

# Scenarios: 12-month profiles, contact industries, with bootstrap 5-95% bands.
# novelty = log(cases / previous peak) in record months, else 0.
prof <- list(
  "Fast, mild (Omicron-like): light rules, two record waves" = list(s = rep(0.40, 12), nov = c(2.3, 1.4, 0, 0, 0, 0, 0.7, 0, 0, 0, 0, 0)),
  "Slow, severe (2020-like): strict rules, one early record" = list(s = c(0.40, 0.65, 0.65, 0.55, 0.55, 0.55, 0.55, 0.55, 0.60, 0.60, 0.60, 0.60), nov = c(5.7, 0.7, 0, 0, 0, 0, 0, 0, 0.2, 1.2, 0, 0)),
  "Strict rules, no new records" = list(s = rep(0.65, 12), nov = rep(0, 12)),
  "Light rules, no new records" = list(s = rep(0.40, 12), nov = rep(0, 12)))
sc <- do.call(rbind, lapply(names(prof), function(n) {
  x <- prof[[n]]
  draws <- sapply(seq_len(nrow(boot)), function(i) (contact_s[i]) * x$s + contact_n[i] * x$nov)
  data.frame(scenario = n, month = 1:12, stringency = 100 * x$s, novelty = x$nov,
             pct_mid = 100 * (exp(apply(draws, 1, median)) - 1),
             pct_lo5 = 100 * (exp(apply(draws, 1, quantile, .05)) - 1),
             pct_hi95 = 100 * (exp(apply(draws, 1, quantile, .95)) - 1),
             year_mean_mid = 100 * (exp(mean(apply(draws, 1, median))) - 1))
}))
write.csv(sc, file.path(out, "round3_scenarios.csv"), row.names = FALSE)
p2 <- ggplot(sc, aes(month, pct_mid, colour = scenario, fill = scenario)) +
  geom_ribbon(aes(ymin = pct_lo5, ymax = pct_hi95), alpha = .15, colour = NA) + geom_line() +
  scale_x_continuous(breaks = 1:12) +
  labs(x = "Month of epidemic", y = "Contact-intensive spending vs baseline (%)", colour = NULL, fill = NULL,
       title = "Simulated contact-intensive spending under four epidemic profiles",
       subtitle = "Stringency + record-breaking cases; 5-95% month-block bootstrap band") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", legend.direction = "vertical")
ggsave(file.path(out, "round3_scenarios.png"), p2, width = 8, height = 5.5, dpi = 150)
print(eq, digits = 3)
print(unique(sc[c("scenario", "year_mean_mid")]), digits = 3)
