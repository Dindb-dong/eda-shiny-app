# Slide figures: record-breaking case months and contact-intensive spending (Korea, 2020-2022).
suppressPackageStartupMessages(library(ggplot2))
load("results/regression/round3_state.RData")
cdk <- read.csv("data/covid_daily.csv"); cdk <- cdk[cdk$country_code == "KOR", ]
cdk$month <- as.integer(format(as.Date(cdk$date), "%Y%m"))
mc <- aggregate(jhu_new_confirmed ~ month, cdk, function(x) sum(x, na.rm = TRUE), na.action = na.pass)
mc <- mc[mc$month >= 202001 & mc$month <= 202212, ]
mc$cases <- pmax(mc$jhu_new_confirmed, 1); mc$prev <- c(NA, mc$cases[-nrow(mc)])
c4 <- aggregate(cbind(gap, novelty) ~ month, nat[nat$ct == 1, ], mean)
c4 <- merge(c4, mc[c("month", "cases", "prev")], by = "month")
c4$date <- as.Date(paste0(c4$month, "01"), "%Y%m%d")
c4$dgap <- c(NA, diff(c4$gap))
c4$type <- ifelse(c4$novelty > 0 & c4$month > 202001, "최고치 경신",
                  ifelse(!is.na(c4$prev) & c4$cases > c4$prev, "증가했지만 경신 아님", "감소·정체"))
c4 <- c4[c4$month > 202001, ]
write.csv(c4, "results/regression/slide_record_months.csv", row.names = FALSE)
f <- "Apple SD Gothic Neo"
rec <- c4[c4$type == "최고치 경신", ]
p1 <- ggplot(c4, aes(date, 100 * gap)) +
  geom_rect(data = rec, aes(xmin = date - 14, xmax = date + 14, ymin = -Inf, ymax = Inf), fill = "#f6d9c4", inherit.aes = FALSE) +
  geom_hline(yintercept = 0, colour = "#888888") + geom_line(colour = "#1b2a3d", linewidth = .8) +
  geom_point(data = rec, aes(colour = dgap < 0), size = 3) +
  scale_colour_manual(values = c("TRUE" = "#b95013", "FALSE" = "#9aa5b1"), labels = c("TRUE" = "전월보다 감소", "FALSE" = "감소 안 함"), name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y.%m") +
  labs(x = NULL, y = "대면 소비 (기준선 대비 %)") +
  theme_minimal(base_size = 13, base_family = f) + theme(legend.position = "top", legend.justification = "left", panel.grid.minor = element_blank())
ggsave("docs/slides/record_months.png", p1, width = 9, height = 3.6, dpi = 200, bg = "white")
s <- aggregate(dgap ~ type, c4, mean); s$n <- as.vector(table(c4$type)[s$type]); s$fall <- as.vector(tapply(c4$dgap < 0, c4$type, sum)[s$type])
s$type <- factor(s$type, c("최고치 경신", "증가했지만 경신 아님", "감소·정체"))
p2 <- ggplot(s, aes(type, 100 * dgap, fill = type == "최고치 경신")) + geom_col(width = .6) +
  geom_hline(yintercept = 0, colour = "#888888") +
  geom_text(aes(label = sprintf("%+.1f%%p\n%d/%d개월 감소", 100 * dgap, fall, n), vjust = ifelse(dgap < 0, 1.15, -0.2)), family = f, size = 4.2, lineheight = .95) +
  scale_fill_manual(values = c("TRUE" = "#b95013", "FALSE" = "#bdbdbd"), guide = "none") +
  scale_y_continuous(expand = expansion(mult = .35)) +
  labs(x = NULL, y = "대면 소비 전월 대비 변화") +
  theme_minimal(base_size = 13, base_family = f) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
ggsave("docs/slides/record_vs_other.png", p2, width = 5, height = 3.6, dpi = 200, bg = "white")
print(s)
