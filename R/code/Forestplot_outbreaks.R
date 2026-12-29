library(tidyverse)
library(forestploter)
library(grid)

meta_test <- read_csv("data/meta_testless1.csv")
meta_test <- meta_test %>%
  mutate(
  Category = str_trim(Category),
  is_header = is.na(Incursions) & is.na(Outbreaks)
  )

meta_test <- meta_test %>%
  rowwise() %>%
  mutate(
  proportion = if (is_header) {NA_real_} else {Outbreaks / Incursions},
  lower_CI = if (is_header) {NA_real_} else {binom.test(Outbreaks, Incursions, conf.level = 0.95)$conf.int[1]},
  upper_CI = if (is_header) {NA_real_} else {binom.test(Outbreaks,Incursions,conf.level = 0.95)$conf.int[2]}) %>%
  ungroup()

plot_data <- meta_test %>%
  mutate(
  Category = if_else(is_header,
  Category,paste0("   ", Category)),
  `Outbreaks / Incursions` = if_else(is_header,"",paste0(Outbreaks, "/", Incursions)),
  `Proportion [95% CI]` = if_else(
  is_header,"",sprintf("%.3f [%.3f; %.3f]",proportion,lower_CI,upper_CI)),
  ` ` = strrep(" ", 35)) %>%
  select(Category,`Outbreaks / Incursions`,`Proportion [95% CI]`,` `)

tm <- forest_theme(
  base_size = 11,
  ci_pch = 15,
  ci_col = "#000080",
  ci_fill = "#000080",
  ci_alpha = 1,
  ci_lwd = 1.2,
  ci_Theight = 0.15,
  core = list(bg_params = list(fill = "white")),
  colhead = list(bg_params = list(fill = "white")),
  refline_gp = gpar(col = "grey50",lty = "solid",lwd = 0.8))

p <- forestploter::forest(
  plot_data,
  est = meta_test$proportion,
  lower = meta_test$lower_CI,
  upper = meta_test$upper_CI,
  sizes = 0.25,
  ci_column = 4,
  ref_line = 0,
  xlim = c(0, 1),
  ticks_at = seq(0, 1, by = 0.2),
  xlab = "Outbreak proportion (95% CI)",
  theme = tm)

p <- edit_plot(
  p,
  row = which(meta_test$is_header),
  col = 1,
  gp = gpar(fontface = "bold"))

p <- edit_plot(
  p,
  part = "header",
  gp = gpar(fontface = "bold"))

p <- edit_plot(
  p,
  col = 2,
  part = "body",
  which = "text",
  hjust = 0.5,
  x = unit(0.5, "npc"))

p <- edit_plot(
  p,
  col = 2,
  part = "header",
  which = "text",
  hjust = 0.5,
  x = unit(0.5, "npc"))

plot(p)
png(
  filename = "figures/Figure4_revised3.png",
  width = 3600,
  height = 2600,
  res = 300
)

plot(p)
dev.off()

meta_test %>%
  filter(!is_header) %>%
  select(
    Subgroup,
    Category,
    Incursions,
    Outbreaks,
    proportion,
    lower_CI,
    upper_CI
  )
meta_test

meta_test %>%
  filter(!is_header) %>%
  select(
    Subgroup,
    Category,
    Incursions,
    Outbreaks,
    proportion,
    lower_CI,
    upper_CI
  ) %>%
  write_csv("data/outbreak_proportions3.csv")