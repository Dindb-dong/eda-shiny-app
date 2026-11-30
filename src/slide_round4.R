# Slide figures for round 4 (e-commerce versus in-person card spending). Reads the CSVs written by
# src/regression_round4.R. Run from the repository root: Rscript src/slide_round4.R
suppressPackageStartupMessages(library(ggplot2))
out <- "results/regression"
f <- "Apple SD Gothic Neo"
th <- theme_minimal(base_size = 13, base_family = f) + theme(panel.grid.minor = element_blank())
navy <- "#1b2a3d"; orange <- "#b95013"; grey <- "#9aa5b1"; green <- "#0b735e"

# 1. Korea gap paths, 2020-01..2023-08, strict months (stringency >= 50) shaded.
g <- read.csv(file.path(out, "round4_korea_gaps.csv"))
g$date <- as.Date(paste0(g$month, "01"), "%Y%m%d")
g$label <- factor(c(EC = "온라인 (전자상거래)", C = "대면 업종 (오프라인)", N = "비대면 업종 (오프라인)")[g$series],
                  c("온라인 (전자상거래)", "대면 업종 (오프라인)", "비대면 업종 (오프라인)"))
strict <- unique(g[!is.na(g$s) & g$s >= 0.5, "date", drop = FALSE])
p1 <- ggplot(g, aes(date, 100 * gap, colour = label)) +
  geom_rect(data = strict, aes(xmin = date - 14, xmax = date + 14, ymin = -Inf, ymax = Inf), fill = "#f6d9c4", inherit.aes = FALSE) +
  geom_hline(yintercept = 0, colour = "#888888") + geom_line(linewidth = .8) +
  scale_colour_manual(values = c(green, navy, grey), name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y.%m", expand = expansion(mult = c(.02, .05))) +
  labs(x = NULL, y = "기준선 대비 %", caption = "음영: 규제 강도 50 이상인 달 · 기준선: 2014–2019 추세와 계절성") +
  th + theme(legend.position = "top", legend.justification = "left")
ggsave("docs/slides/round4_gap_paths.png", p1, width = 9, height = 3.8, dpi = 200, bg = "white")

# 2. Offset per 10 stringency points, trillion KRW per month at 2019 levels.
a <- read.csv(file.path(out, "round4_accounting.csv"))
row <- function(q) a[a$quantity == q, ]
o <- rbind(cbind(item = "대면 소비 감소", row("C_per10_trn")), cbind(item = "온라인 증가", row("EC_per10_trn")),
           cbind(item = "순변화 (비대면 포함)", row("net_per10_trn")))
o$item <- factor(o$item, o$item)
r <- row("R10")
p2 <- ggplot(o, aes(item, estimate, fill = item)) + geom_col(width = .6) +
  geom_errorbar(aes(ymin = lo5, ymax = hi95), width = .15, colour = "#555555") +
  geom_hline(yintercept = 0, colour = "#888888") +
  geom_text(aes(y = ifelse(estimate < 0, 0, hi95), label = sprintf("%+.2f", estimate)), vjust = -0.6, family = f, size = 4.2) +
  scale_fill_manual(values = c(navy, green, orange), guide = "none") +
  scale_y_continuous(expand = expansion(mult = .2)) +
  labs(x = NULL, y = "규제 강도 10pt당 (조 원/월)",
       subtitle = sprintf("회복률 %.0f%% (90%% %.0f–%.0f%%)", 100 * r$estimate, 100 * r$lo5, 100 * r$hi95)) +
  th + theme(panel.grid.major.x = element_blank())
ggsave("docs/slides/round4_offset.png", p2, width = 5.5, height = 3.8, dpi = 200, bg = "white")

# 3. Taiwan: online versus offline change by category, alert (restrictions) vs Omicron (records only).
t <- read.csv(file.path(out, "round4_taiwan_tests.csv"))
t <- t[t$id == "TW_GRID" & grepl("^(online|offline) ", t$series), ]
t$channel <- factor(ifelse(grepl("^online", t$series), "온라인", "오프라인"), c("오프라인", "온라인"))
cat_ko <- c(FD = "식품·외식", CT = "의류", EE = "보건·교육·여가", TR = "교통·차량", LG = "숙박·가구·가전", DP = "종합소매", OT = "기타")
t$cat <- factor(cat_ko[sub("^(online|offline) ", "", t$series)], cat_ko)
t$episode <- factor(ifelse(grepl("^A", t$contrast), "2021 3급 경계 (규제)", "2022 오미크론 (최고치 경신, 규제 없음)"),
                    c("2021 3급 경계 (규제)", "2022 오미크론 (최고치 경신, 규제 없음)"))
p3 <- ggplot(t, aes(cat, 100 * (exp(effect) - 1), fill = channel)) +
  geom_col(position = position_dodge(.75), width = .7) + geom_hline(yintercept = 0, colour = "#888888") +
  facet_wrap(~episode) + scale_fill_manual(values = c("오프라인" = navy, "온라인" = green), name = NULL) +
  labs(x = NULL, y = "평년 대비 계절 변화 (%)", caption = "규제: 5–7월 vs 3–4월 · 오미크론: 4–5월 vs 3월 · 평년 = 2014–2019, 2023–2026") +
  th + theme(legend.position = "top", legend.justification = "left", panel.grid.major.x = element_blank(),
             axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("docs/slides/round4_taiwan_alert.png", p3, width = 9.5, height = 4.2, dpi = 200, bg = "white")
