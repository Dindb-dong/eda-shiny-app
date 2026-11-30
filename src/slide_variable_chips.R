# Slide figure: every variable tested against card spending, drawn as chips coloured by outcome.
suppressPackageStartupMessages(library(ggplot2))
chips <- data.frame(
  label = c("규제 강도", "수도권 거리두기 단계", "확진자 최고치 경신",
            "이동량 (규제 효과의 32% 매개)", "이벤트 달 (비대면 업종만)",
            "확진자 수", "사망자 수", "재난지원금", "소비자심리", "시도별 확진자", "기온 이상", "비 오는 날",
            "비 오는 날 × 규제", "대면 업종 비중 × 규제", "고령 비율 × 규제", "인구밀도 × 규제",
            "지원금 × 지역 소득", "국경봉쇄 × 관광 의존도", "영업·모임 제한", "이동 제한", "백신 접종률",
            "피로 누적", "주가", "환율", "백신패스", "관심도 (위키 조회수)", "억눌린 소비 반등",
            "미세먼지 (데이터 부족)"),
  kind = c(rep("남음", 3), rep("부분", 2), rep("기각", 22), "검정 불가"))
chips$kind <- factor(chips$kind, c("남음", "부분", "기각", "검정 불가"))
# Flow layout: width ~ character count, wrap at the panel edge.
w <- nchar(chips$label) * 0.82 + 1.9
x <- numeric(nrow(chips)); y <- numeric(nrow(chips)); cx <- 0; cy <- 0
for (i in seq_len(nrow(chips))) {
  if (cx + w[i] > 56) { cx <- 0; cy <- cy - 1 }
  x[i] <- cx + w[i] / 2; y[i] <- cy; cx <- cx + w[i] + 0.6
}
chips$x <- x; chips$y <- y
fills <- c("남음" = "#d1f1e8", "부분" = "#fde8d9", "기각" = "#e3e7ec", "검정 불가" = "#ffffff")
cols <- c("남음" = "#0b735e", "부분" = "#b95013", "기각" = "#4e5968", "검정 불가" = "#8a94a0")
p <- ggplot(chips, aes(x, y, label = label, fill = kind, colour = kind)) +
  geom_label(family = "Apple SD Gothic Neo", size = 4.3, label.r = unit(0.5, "lines"),
             label.padding = unit(0.45, "lines"), linewidth = 0.25, fontface = ifelse(chips$kind %in% c("남음", "부분"), "bold", "plain")) +
  scale_fill_manual(values = fills, name = NULL, drop = FALSE) +
  scale_colour_manual(values = cols, name = NULL, drop = FALSE) +
  scale_x_continuous(limits = c(-0.3, 56.5)) + scale_y_continuous(expand = expansion(add = 0.6)) +
  theme_void(base_family = "Apple SD Gothic Neo", base_size = 13) +
  theme(legend.position = "top", legend.justification = "left") +
  guides(fill = guide_legend(override.aes = list(label = "", size = 3)), colour = "none")
ggsave("docs/slides/variable_chips.png", p, width = 10, height = 0.9 + 0.55 * (1 - min(y)), dpi = 200, bg = "white")
