# Slide figure: every variable tested against card spending, drawn as chips coloured by outcome.
suppressPackageStartupMessages(library(ggplot2))
chips <- data.frame(
  label = c("Stringency", "Capital-area distancing level", "Record-high case month",
            "Mobility (mediates 32% of stringency)", "Event months (non-contact only)",
            "Case count", "Deaths", "Relief payments", "Consumer sentiment", "Regional cases", "Temperature anomaly", "Rainy days",
            "Rain × stringency", "Contact share × stringency", "Elderly share × stringency", "Density × stringency",
            "Relief × regional income", "Border closure × tourism", "Business/gathering limits", "Movement limits", "Vaccination rate",
            "Pandemic fatigue", "Stock index", "Exchange rate", "Vaccine pass", "Attention (Wikipedia views)", "Pent-up rebound",
            "Fine dust (too little data)"),
  kind = c(rep("Kept", 3), rep("Partial", 2), rep("Rejected", 22), "Not testable"))
chips$kind <- factor(chips$kind, c("Kept", "Partial", "Rejected", "Not testable"))
# Flow layout: width ~ character count, wrap at the panel edge.
w <- nchar(chips$label) * 0.5 + 1.9
x <- numeric(nrow(chips)); y <- numeric(nrow(chips)); cx <- 0; cy <- 0
for (i in seq_len(nrow(chips))) {
  if (cx + w[i] > 56) { cx <- 0; cy <- cy - 1 }
  x[i] <- cx + w[i] / 2; y[i] <- cy; cx <- cx + w[i] + 0.6
}
chips$x <- x; chips$y <- y
fills <- c("Kept" = "#d1f1e8", "Partial" = "#fde8d9", "Rejected" = "#e3e7ec", "Not testable" = "#ffffff")
cols <- c("Kept" = "#0b735e", "Partial" = "#b95013", "Rejected" = "#4e5968", "Not testable" = "#8a94a0")
p <- ggplot(chips, aes(x, y, label = label, fill = kind, colour = kind)) +
  geom_label(family = "Helvetica", size = 4.3, label.r = unit(0.5, "lines"),
             label.padding = unit(0.45, "lines"), linewidth = 0.25, fontface = ifelse(chips$kind %in% c("Kept", "Partial"), "bold", "plain")) +
  scale_fill_manual(values = fills, name = NULL, drop = FALSE) +
  scale_colour_manual(values = cols, name = NULL, drop = FALSE) +
  scale_x_continuous(limits = c(-0.3, 56.5)) + scale_y_continuous(expand = expansion(add = 0.6)) +
  theme_void(base_family = "Helvetica", base_size = 13) +
  theme(legend.position = "top", legend.justification = "left") +
  guides(fill = guide_legend(override.aes = list(label = "", size = 3)), colour = "none")
ggsave("docs/slides/variable_chips.png", p, width = 10, height = 0.9 + 0.55 * (1 - min(y)), dpi = 200, bg = "white")
