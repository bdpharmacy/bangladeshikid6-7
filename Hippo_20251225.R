# Remove all
rm(list = ls(all.names = TRUE))

setwd("C:/Users/badal/Desktop/Project/004_Bangladeshi_Child/02_Brain_Structure_and_Function")

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(ggpubr)
library(reshape2)

#####################################################
# 1. Read data and compute stats
#####################################################

hs <- read_excel("kids_brain_20251225.xlsx", sheet = "hippo")

hs <- hs %>%
  mutate(
    Sex = factor(Sex, levels = c("Boys", "Girls"))
  )

region_cols <- names(hs)[!(names(hs) %in% c("Subjid", "Sex"))]

hippo_stats <- map_dfr(region_cols, function(reg) {
  tmp <- hs %>%
    select(Sex, !!sym(reg)) %>%
    filter(!is.na(!!sym(reg)))

  t_res <- t.test(tmp[[reg]] ~ tmp$Sex)

  mean_boys  <- mean(tmp[[reg]][tmp$Sex == "Boys"])
  mean_girls <- mean(tmp[[reg]][tmp$Sex == "Girls"])

  tibble(
    Region     = reg,
    mean_Boys  = mean_boys,
    mean_Girls = mean_girls,
    diff_pct   = (mean_boys - mean_girls) / mean_girls * 100,
    p.value    = t_res$p.value
  )
})

hippo_stats <- hippo_stats %>%
  mutate(p.fdr = p.adjust(p.value, method = "fdr"))

#####################################################
# 2. Long format and factor levels (Hippocampus first)
#####################################################

long.hs <- melt(
  hs,
  id.vars = c("Subjid", "Sex"),
  variable.name = "Region",
  value.name = "Value"
)

long.hs$Sex <- factor(long.hs$Sex, levels = c("Boys", "Girls"))

# Join FDR p values
long.hs <- long.hs %>%
  left_join(hippo_stats %>% select(Region, p.value, p.fdr), by = "Region")

# Label positions for FDR text
label_df <- long.hs %>%
  group_by(Region) %>%
  summarise(y.position = max(Value, na.rm = TRUE) * 1.05) %>%
  left_join(
    hippo_stats %>%
      transmute(
        Region,
        label = paste0("FDR p = ", signif(p.fdr, 3))
      ),
    by = "Region"
  )

#####################################################
# 3. Violin plot with Hippocampus first
#####################################################

ggplot(long.hs, aes(x = Sex, y = Value, fill = Sex)) +
  geom_violin(trim = FALSE, alpha = 0.4, color = NA) +
  geom_jitter(aes(color = Sex),
              width = 0.15,
              size = 2, shape = 21, fill = "white", stroke = 1,
              alpha = 0.7) +
  stat_summary(fun = mean,
               geom = "point",
               shape = 23,
               size = 2.5,
               fill = "white",
               color = "black") +
  stat_summary(fun.data = mean_cl_normal,
               geom = "errorbar",
               width = 0.15,
               color = "black") +
  facet_wrap(~ Region, scales = "free_y", ncol = 6) +
  scale_fill_manual(values = c("Boys" = "green", "Girls" = "purple")) +
  scale_color_manual(values = c("Boys" = "blue3", "Girls" = "deeppink")) +
  geom_text(
    data = label_df,
    aes(x = 1.5, y = y.position, label = label),
    inherit.aes = FALSE,
    size = 3.5,
    vjust = 0
  ) +
  ylab("Volume (mm3)") +
  theme_pubclean() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    text = element_text(size = 18),
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 0, vjust = 1, hjust = 0.5),
    axis.title.x = element_blank()
  )

ggsave("Hippocampal_subfield_violin_FDR.svg",
       width = 13,
       height = 9)
