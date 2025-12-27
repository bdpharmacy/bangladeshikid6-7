# Remove all
rm(list = ls(all.names = TRUE))
setwd("C:/Users/badal/Desktop/Project/004_Bangladeshi_Child/02_Brain_Structure_and_Function")
library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(svglite)

#####################################################
# APARC
#####################################################
#####################################################
# 1. Read data and compute stats from raw_data
#####################################################

# Read the latest file
raw <- read_excel("kids_brain_20251225.xlsx", sheet = "aparc")  # sheet names from new file [file:2]

# Recode sex (1 = Female, 2 = Male)
raw <- raw %>%
  mutate(Sex = ifelse(`Sex (female=1; male=2)` == 1, "Female", "Male"))

# Region columns: all except ID and sex
region_cols <- names(raw)[!(names(raw) %in% c("subjid", "Sex (female=1; male=2)", "Sex"))]

# Per-region Welch t-test, means, % difference, raw p
p_summary <- map_dfr(region_cols, function(reg) {
  tmp <- raw %>%
    select(Sex, !!sym(reg)) %>%
    filter(!is.na(!!sym(reg)))

  t_res <- t.test(tmp[[reg]] ~ tmp$Sex)   # Welch t-test

  mean_f <- mean(tmp[[reg]][tmp$Sex == "Female"])
  mean_m <- mean(tmp[[reg]][tmp$Sex == "Male"])

  tibble(
    Brain.region = reg,
    Female       = mean_f,
    Male         = mean_m,
    Difference   = (mean_m - mean_f) / mean_f * 100,  # % diff (Male vs Female)
    p.value      = t_res$p.value
  )
})

# Multiple comparison correction (FDR across regions)
p_summary <- p_summary %>%
  mutate(p.fdr = p.adjust(p.value, method = "fdr"))

#####################################################
# 2. Prepare data for the heatmap (FDR-based)
#####################################################
# Order regions by FDR-corrected p
df <- p_summary %>%
  arrange(p.fdr) %>%
  mutate(
    Brain.region = factor(Brain.region, levels = unique(Brain.region)),
    # categories based on FDR-corrected p-values
    p_category = cut(
      p.fdr,
      breaks = c(-Inf, 0.0001, 0.001, 0.01, 0.05, Inf),
      labels = c("<0.0001", "<0.001", "<0.01", "<0.05", ">0.05")
    ),
    # categories for % difference
    diff_category = cut(
      Difference,
      breaks = c(-Inf, -20, -10, -5, -2, 2, 5, 10, 20, Inf),
      labels = c("≤-20", "-19.99 to -10", "-9.99 to -5", "-4.99 to -2",
                 "-1.99 to 1.99", "2 to 4.99", "5 to 9.99",
                 "10 to 19.99", "≥20")
    )
  )

df_long <- df %>%
  select(Brain.region, p.fdr, Difference, p_category, diff_category) %>%
  pivot_longer(
    cols = c(p.fdr, Difference),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  mutate(
    Category = ifelse(
      Metric == "p.fdr",
      as.character(p_category),
      as.character(diff_category)
    )
  )

#####################################################
# Plot heatmap with corrected p values
#####################################################

category_colors <- c(
  # p.fdr colors
  "<0.0001" = "#CDE5D2",
  "<0.001"  = "#9CCEA7",
  "<0.01"   = "#6CBA7D",
  "<0.05"   = "#40AD5A",
  ">0.05"   = "#228838",
  # % difference colors
  "≤-20"            = "#F7C6C7",
  "-19.99 to -10"   = "#F4A6A8",
  "-9.99 to -5"     = "#F08080",
  "-4.99 to -2"     = "#F4978E",
  "-1.99 to 1.99"   = "#F7F7F7",
  "2 to 4.99"       = "#A7C7E7",
  "5 to 9.99"       = "#6CA0DC",
  "10 to 19.99"     = "#4682B4",
  "≥20"             = "#27408B"
)

df_long <- df_long %>%
  mutate(
    text_color = ifelse(
      Category %in% c(">0.05", "≥20", "10 to 19.99", "5 to 9.99", "2 to 4.99"),
      "white", "black"
    )
  )

ggplot(df_long, aes(x = Metric, y = Brain.region, fill = Category)) +
  geom_tile(color = "white") +
  geom_text(aes(
    label = ifelse(
      Metric == "p.fdr",
      sprintf("%.3g", Value),     # FDR-corrected p
      sprintf("%.1f", Value)      # % difference
    ),
    color = text_color
  ), size = 4) +
  scale_color_identity() +
  scale_fill_manual(values = category_colors, name = "Category") +
  scale_x_discrete(
    limits = c("p.fdr", "Difference"),
    labels = c("p.fdr" = "p value", "Difference" = "% difference"),
    position = "top"
  ) +
  scale_y_discrete(limits = rev(levels(df$Brain.region)), name = "Aparc") +
  labs(title = "", x = "") +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x  = element_text(size = 14, face = "bold"),
    axis.ticks.x = element_blank(),
    panel.grid   = element_blank()
  )

ggsave("aparc_brain_volume_fdr.svg", width = 7, height = 10, device = svglite)


#####################################################
# ASEG
#####################################################
#####################################################
# 1. Read data and compute stats from raw_data
#####################################################

# Read the latest file
raw <- read_excel("kids_brain_20251225.xlsx", sheet = "aseg")  # sheet names from new file [file:2]

# Recode sex (1 = Female, 2 = Male)
raw <- raw %>%
  mutate(Sex = ifelse(`Sex (female=1; male=2)` == 1, "Female", "Male"))

# Region columns: all except ID and sex
region_cols <- names(raw)[!(names(raw) %in% c("subjid", "Sex (female=1; male=2)", "Sex"))]

# Per-region Welch t-test, means, % difference, raw p
p_summary <- map_dfr(region_cols, function(reg) {
  tmp <- raw %>%
    select(Sex, !!sym(reg)) %>%
    filter(!is.na(!!sym(reg)))

  t_res <- t.test(tmp[[reg]] ~ tmp$Sex)   # Welch t-test

  mean_f <- mean(tmp[[reg]][tmp$Sex == "Female"])
  mean_m <- mean(tmp[[reg]][tmp$Sex == "Male"])

  tibble(
    Brain.region = reg,
    Female       = mean_f,
    Male         = mean_m,
    Difference   = (mean_m - mean_f) / mean_f * 100,  # % diff (Male vs Female)
    p.value      = t_res$p.value
  )
})

# Multiple comparison correction (FDR across regions)
p_summary <- p_summary %>%
  mutate(p.fdr = p.adjust(p.value, method = "fdr"))

#####################################################
# 2. Prepare data for the heatmap (FDR-based)
#####################################################
# Order regions by FDR-corrected p
df <- p_summary %>%
  arrange(p.fdr) %>%
  mutate(
    Brain.region = factor(Brain.region, levels = unique(Brain.region)),
    # categories based on FDR-corrected p-values
    p_category = cut(
      p.fdr,
      breaks = c(-Inf, 0.0001, 0.001, 0.01, 0.05, Inf),
      labels = c("<0.0001", "<0.001", "<0.01", "<0.05", ">0.05")
    ),
    # categories for % difference
    diff_category = cut(
      Difference,
      breaks = c(-Inf, -20, -10, -5, -2, 2, 5, 10, 20, Inf),
      labels = c("≤-20", "-19.99 to -10", "-9.99 to -5", "-4.99 to -2",
                 "-1.99 to 1.99", "2 to 4.99", "5 to 9.99",
                 "10 to 19.99", "≥20")
    )
  )

df_long <- df %>%
  select(Brain.region, p.fdr, Difference, p_category, diff_category) %>%
  pivot_longer(
    cols = c(p.fdr, Difference),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  mutate(
    Category = ifelse(
      Metric == "p.fdr",
      as.character(p_category),
      as.character(diff_category)
    )
  )

#####################################################
# Plot heatmap with corrected p values
#####################################################

category_colors <- c(
  # p.fdr colors
  "<0.0001" = "#CDE5D2",
  "<0.001"  = "#9CCEA7",
  "<0.01"   = "#6CBA7D",
  "<0.05"   = "#40AD5A",
  ">0.05"   = "#228838",
  # % difference colors
  "≤-20"            = "#F7C6C7",
  "-19.99 to -10"   = "#F4A6A8",
  "-9.99 to -5"     = "#F08080",
  "-4.99 to -2"     = "#F4978E",
  "-1.99 to 1.99"   = "#F7F7F7",
  "2 to 4.99"       = "#A7C7E7",
  "5 to 9.99"       = "#6CA0DC",
  "10 to 19.99"     = "#4682B4",
  "≥20"             = "#27408B"
)

df_long <- df_long %>%
  mutate(
    text_color = ifelse(
      Category %in% c(">0.05", "≥20", "10 to 19.99", "5 to 9.99", "2 to 4.99"),
      "white", "black"
    )
  )

ggplot(df_long, aes(x = Metric, y = Brain.region, fill = Category)) +
  geom_tile(color = "white") +
  geom_text(aes(
    label = ifelse(
      Metric == "p.fdr",
      sprintf("%.3g", Value),     # FDR-corrected p
      sprintf("%.1f", Value)      # % difference
    ),
    color = text_color
  ), size = 4) +
  scale_color_identity() +
  scale_fill_manual(values = category_colors, name = "Category") +
  scale_x_discrete(
    limits = c("p.fdr", "Difference"),
    labels = c("p.fdr" = "p value", "Difference" = "% difference"),
    position = "top"
  ) +
  scale_y_discrete(limits = rev(levels(df$Brain.region)), name = "Aseg") +
  labs(title = "", x = "") +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x  = element_text(size = 14, face = "bold"),
    axis.ticks.x = element_blank(),
    panel.grid   = element_blank()
  )

ggsave("aseg_brain_volume_fdr.svg", width = 7, height = 10, device = svglite)



