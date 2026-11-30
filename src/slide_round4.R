# Slide figures for round 4 (e-commerce versus in-person card spending). Reads the CSVs written by
# src/regression_round4.R. Run from the repository root: Rscript src/slide_round4.R
suppressPackageStartupMessages(library(ggplot2))
out <- "results/regression"
f <- "Helvetica"
th <- theme_minimal(base_size = 13, base_family = f) + theme(panel.grid.minor = element_blank())
navy <- "#1b2a3d"; orange <- "#b95013"; grey <- "#9aa5b1"; green <- "#0b735e"

# 1. Korea gap paths, 2020-01..2023-08, strict months (stringency >= 50) shaded.
g <- read.csv(file.path(out, "round4_korea_gaps.csv"))
g$date <- as.Date(paste0(g$month, "01"), "%Y%m%d")
g$label <- factor(c(EC = "Online (e-commerce)", C = "Contact industries (offline)", N = "Non-contact industries (offline)")[g$series],
                  c("Online (e-commerce)", "Contact industries (offline)", "Non-contact industries (offline)"))
strict <- unique(g[!is.na(g$s) & g$s >= 0.5, "date", drop = FALSE])
p1 <- ggplot(g, aes(date, 100 * gap, colour = label)) +
  geom_rect(data = strict, aes(xmin = date - 14, xmax = date + 14, ymin = -Inf, ymax = Inf), fill = "#f6d9c4", inherit.aes = FALSE) +
  geom_hline(yintercept = 0, colour = "#888888") + geom_line(linewidth = .8) +
  scale_colour_manual(values = c(green, navy, grey), name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y.%m", expand = expansion(mult = c(.02, .05))) +
  labs(x = NULL, y = "% vs. baseline", caption = "Shaded: stringency ≥ 50 · Baseline: 2014–2019 trend and seasonality") +
  th + theme(legend.position = "top", legend.justification = "left")
ggsave("docs/slides/round4_gap_paths.png", p1, width = 9, height = 3.8, dpi = 200, bg = "white")

# 2. Offset per 10 stringency points, trillion KRW per month at 2019 levels.
a <- read.csv(file.path(out, "round4_accounting.csv"))
row <- function(q) a[a$quantity == q, ]
o <- rbind(cbind(item = "In-person loss", row("C_per10_trn")), cbind(item = "Online gain", row("EC_per10_trn")),
           cbind(item = "Net (incl. non-contact)", row("net_per10_trn")))
o$item <- factor(o$item, o$item)
r <- row("R10")
p2 <- ggplot(o, aes(item, estimate, fill = item)) + geom_col(width = .6) +
  geom_errorbar(aes(ymin = lo5, ymax = hi95), width = .15, colour = "#555555") +
  geom_hline(yintercept = 0, colour = "#888888") +
  geom_text(aes(y = ifelse(estimate < 0, 0, hi95), label = sprintf("%+.2f", estimate)), vjust = -0.6, family = f, size = 4.2) +
  scale_fill_manual(values = c(navy, green, orange), guide = "none") +
  scale_y_continuous(expand = expansion(mult = .2)) +
  labs(x = NULL, y = "Per 10 stringency pts (trillion KRW/month)",
       subtitle = sprintf("Online recovers %.0f%% of the loss (90%%: %.0f–%.0f%%)", 100 * r$estimate, 100 * r$lo5, 100 * r$hi95)) +
  th + theme(panel.grid.major.x = element_blank())
ggsave("docs/slides/round4_offset.png", p2, width = 5.5, height = 3.8, dpi = 200, bg = "white")

# 3. Taiwan: online versus offline change by category, alert (restrictions) vs Omicron (records only).
t <- read.csv(file.path(out, "round4_taiwan_tests.csv"))
t <- t[t$id == "TW_GRID" & grepl("^(online|offline) ", t$series), ]
t$channel <- factor(ifelse(grepl("^online", t$series), "Online", "Offline"), c("Offline", "Online"))
cat_en <- c(FD = "Food & dining", CT = "Apparel", EE = "Health/edu/leisure", TR = "Transport", LG = "Lodging/home", DP = "General retail", OT = "Other")
t$cat <- factor(cat_en[sub("^(online|offline) ", "", t$series)], cat_en)
t$episode <- factor(ifelse(grepl("^A", t$contrast), "2021 Level 3 alert (restrictions)", "2022 Omicron (records, no restrictions)"),
                    c("2021 Level 3 alert (restrictions)", "2022 Omicron (records, no restrictions)"))
p3 <- ggplot(t, aes(cat, 100 * (exp(effect) - 1), fill = channel)) +
  geom_col(position = position_dodge(.75), width = .7) + geom_hline(yintercept = 0, colour = "#888888") +
  facet_wrap(~episode) + scale_fill_manual(values = c("Offline" = navy, "Online" = green), name = NULL) +
  labs(x = NULL, y = "Seasonal change vs. normal years (%)", caption = "Alert: May–Jul vs Mar–Apr · Omicron: Apr–May vs Mar · Normal = 2014–2019, 2023–2026") +
  th + theme(legend.position = "top", legend.justification = "left", panel.grid.major.x = element_blank(),
             axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("docs/slides/round4_taiwan_alert.png", p3, width = 9.5, height = 4.2, dpi = 200, bg = "white")
