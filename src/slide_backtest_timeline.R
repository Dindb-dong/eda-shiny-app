# Slide figure: training and validation windows of the rolling-origin backtest.
suppressPackageStartupMessages(library(ggplot2))
origins <- as.Date(c("2021-01-01", "2021-04-01", "2021-07-01", "2021-10-01", "2022-01-01", "2022-04-01", "2022-07-01"))
add_m <- function(d, k) seq(d, by = paste(k, "months"), length.out = 2)[2]
d <- do.call(rbind, lapply(seq_along(origins), function(i) {
  o <- origins[i]
  rbind(data.frame(row = i, part = "학습", start = as.Date("2020-01-01"), end = o),
        data.frame(row = i, part = "검증 (6개월)", start = o, end = add_m(o, 6)))
}))
d$part <- factor(d$part, c("학습", "검증 (6개월)"))
p <- ggplot(d, aes(xmin = start, xmax = end, ymin = row - .36, ymax = row + .36, fill = part)) +
  geom_rect() +
  scale_fill_manual(values = c("학습" = "#c9d3df", "검증 (6개월)" = "#2464bd"), name = NULL) +
  scale_y_reverse(breaks = 1:7, labels = paste0(format(origins, "%Y.%m"), " 예측")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y.%m", expand = expansion(add = c(0, 25))) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 13, base_family = "Apple SD Gothic Neo") +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), plot.margin = margin(5, 22, 5, 5))
ggsave("docs/slides/backtest_timeline.png", p, width = 9, height = 3.4, dpi = 200, bg = "white")
