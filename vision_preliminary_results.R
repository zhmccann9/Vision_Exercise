library(readxl)

erg_a <- read_excel("/mnt/c/Users/zhmcc/Desktop/erg_A.xlsx")
erg_b <- read_excel("/mnt/c/Users/zhmcc/Desktop/erg_B.xlsx")


library(dplyr)
library(purrr)
library(tidyr)



means_wide <- erg_a %>%
  # keep just what we need
  select(flash_intensity, phase, group, outcome) %>%
  # average within each combo
  group_by(flash_intensity, group, phase) %>%
  summarise(mean_value = mean(outcome, na.rm = TRUE), .groups = "drop") %>%
  # make column names like "control_mid", "control_final", ...
  mutate(colname = paste(group, phase, sep = "_")) %>%
  select(flash_intensity, colname, mean_value) %>%
  # spread to wide: 1 row per flash_intensity
  pivot_wider(
    names_from = colname,
    values_from = mean_value
  ) %>%
  arrange(as.numeric(flash_intensity))

means_wide

# 1) drop the bad 10th replicate if present
long_clean <- erg_a %>%
  filter(is.na(replicate) | rep <= 9)

# 2) means per flash/group/phase
means_tbl <- long_clean %>%
  group_by(flash_intensity, group, phase) %>%
  summarise(mean_value = mean(outcome, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = c(group, phase),
    values_from = mean_value,
    names_sep = "_"
  )
# this will give columns like:
# control_mid, control_final, experimental_mid, experimental_final

# 3) t-tests per flash/group
tt_tbl <- long_clean %>%
  select(flash_intensity, group, phase, rep, outcome) %>%
  pivot_wider(
    names_from = phase,
    values_from = outcome
  ) %>%
  group_by(flash_intensity, group) %>%
  summarise(
    {
      # keep only complete pairs
      ok <- !is.na(mid) & !is.na(final)
      mid_vals   <- mid[ok]
      final_vals <- final[ok]
      
      if (length(mid_vals) < 2) {
        tibble(
          diff_mean = NA_real_,
          t = NA_real_,
          p = NA_real_
        )
      } else {
        tt <- t.test(mid_vals, final_vals, paired = TRUE)
        tibble(
          diff_mean = mean(mid_vals - final_vals),
          t = unname(tt$statistic),
          p = tt$p.value
        )
      }
    },
    .groups = "drop"
  ) %>%
  # spread control vs experimental across columns
  pivot_wider(
    names_from = group,
    values_from = c(diff_mean, t, p),
    names_sep = "_"
  )

# 4) combine means + t-test results
final_table <- means_tbl %>%
  left_join(tt_tbl, by = "flash_intensity") %>%
  select(
    flash_intensity,
    # controls
    control_mid,
    control_final,
    control_diff  = diff_mean_control,
    control_t     = t_control,
    control_p     = p_control,
    # experimental
    experimental_mid,
    experimental_final,
    experimental_diff  = diff_mean_experimental,
    experimental_t     = t_experimental,
    experimental_p     = p_experimental
  ) %>%
  arrange(flash_intensity)


write.csv(final_table, "erg_a_results.csv", row.names = FALSE)


library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)


## 1) Clean long data
long_plot <- erg_a %>%
  filter(is.na(replicate) | rep <= 9)

## 2) rebuild the t-test table 
tt_tbl <- long_plot %>%
  select(flash_intensity, group, phase, rep, outcome) %>%
  pivot_wider(
    names_from = phase,
    values_from = outcome
  ) %>%
  group_by(flash_intensity, group) %>%
  summarise(
    {
      ok <- !is.na(mid) & !is.na(final)
      mid_vals   <- mid[ok]
      final_vals <- final[ok]
      
      if (length(mid_vals) < 2) {
        tibble(
          diff_mean = NA_real_,
          t = NA_real_,
          p = NA_real_
        )
      } else {
        tt <- t.test(mid_vals, final_vals, paired = TRUE)
        tibble(
          diff_mean = mean(mid_vals - final_vals),
          t = unname(tt$statistic),
          p = tt$p.value
        )
      }
    },
    .groups = "drop"
  )

## 3 STARS!
# place star a bit above that group's max, and at x=1.1 (control) or 1.9 (experimental)
star_pos <- long_plot %>%
  group_by(flash_intensity, group) %>%
  summarise(y_max = max(outcome, na.rm = TRUE), .groups = "drop") %>%
  left_join(tt_tbl, by = c("flash_intensity", "group")) %>%
  mutate(
    label = ifelse(!is.na(p) & p <= 0.05, "*", NA_character_),
    y_star = y_max * 1.05,
    x_star = ifelse(group == "control", 1.1, 1.9)  # <-- key bit
  ) %>%
  filter(!is.na(label))

## 4) plot
p <- ggplot(long_plot,
            aes(x = phase,
                y = outcome,
                fill = group)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  facet_wrap(~ flash_intensity, scales = "free_y") +
  geom_text(
    data = star_pos,
    aes(x = x_star,
        y = y_star,
        label = label),
    inherit.aes = FALSE,
    size = 6
  ) +
  labs(
    x = "Phase",
    y = "Outcome",
    fill = "Group",
    title = "Mid vs Final by Flash Intensity and Group"
  ) +
  theme_minimal()

p
getwd()





# plot
ggplot2::ggsave(
  filename = "/mnt/c/Users/zhmcc/Desktop/flash_boxplot.png",
  plot = p,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# table
write.csv(final_table,
          "/mnt/c/Users/zhmcc/Desktop/flash_ttest_table.csv",
          row.names = FALSE)




##erg B

library(dplyr)
library(purrr)
library(tidyr)



means_wide <- erg_b %>%
  # keep just what we need
  select(flash_intensity, phase, group, outcome) %>%
  # average within each combo
  group_by(flash_intensity, group, phase) %>%
  summarise(mean_value = mean(outcome, na.rm = TRUE), .groups = "drop") %>%
  # make column names like "control_mid", "control_final", ...
  mutate(colname = paste(group, phase, sep = "_")) %>%
  select(flash_intensity, colname, mean_value) %>%
  # spread to wide: 1 row per flash_intensity
  pivot_wider(
    names_from = colname,
    values_from = mean_value
  ) %>%
  arrange(as.numeric(flash_intensity))

means_wide

# 1) drop missing value
long_clean <- erg_b %>%
  filter(is.na(replicate) | rep <= 9)

# 2) means flash/group/phase
means_tbl <- long_clean %>%
  group_by(flash_intensity, group, phase) %>%
  summarise(mean_value = mean(outcome, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = c(group, phase),
    values_from = mean_value,
    names_sep = "_"
  )


# 3) t-tests flash/group
tt_tbl <- long_clean %>%
  select(flash_intensity, group, phase, rep, outcome) %>%
  pivot_wider(
    names_from = phase,
    values_from = outcome
  ) %>%
  group_by(flash_intensity, group) %>%
  summarise(
    {
      # keep only complete pairs
      ok <- !is.na(mid) & !is.na(final)
      mid_vals   <- mid[ok]
      final_vals <- final[ok]
      
      if (length(mid_vals) < 2) {
        tibble(
          diff_mean = NA_real_,
          t = NA_real_,
          p = NA_real_
        )
      } else {
        tt <- t.test(mid_vals, final_vals, paired = TRUE)
        tibble(
          diff_mean = mean(mid_vals - final_vals),
          t = unname(tt$statistic),
          p = tt$p.value
        )
      }
    },
    .groups = "drop"
  ) %>%
  # spread control vs experimental across columns
  pivot_wider(
    names_from = group,
    values_from = c(diff_mean, t, p),
    names_sep = "_"
  )

# 4) combine means + t-test 
final_table <- means_tbl %>%
  left_join(tt_tbl, by = "flash_intensity") %>%
  select(
    flash_intensity,
    # controls
    control_mid,
    control_final,
    control_diff  = diff_mean_control,
    control_t     = t_control,
    control_p     = p_control,
    # experimental
    experimental_mid,
    experimental_final,
    experimental_diff  = diff_mean_experimental,
    experimental_t     = t_experimental,
    experimental_p     = p_experimental
  ) %>%
  arrange(flash_intensity)


write.csv(final_table, "erg_b_results.csv", row.names = FALSE)


library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)


## 1) clean long data
# drop replicate 10 if present
long_plot <- erg_b %>%
  filter(is.na(replicate) | rep <= 9)

##  2) t-test table
tt_tbl <- long_plot %>%
  select(flash_intensity, group, phase, rep, outcome) %>%
  pivot_wider(
    names_from = phase,
    values_from = outcome
  ) %>%
  group_by(flash_intensity, group) %>%
  summarise(
    {
      ok <- !is.na(mid) & !is.na(final)
      mid_vals   <- mid[ok]
      final_vals <- final[ok]
      
      if (length(mid_vals) < 2) {
        tibble(
          diff_mean = NA_real_,
          t = NA_real_,
          p = NA_real_
        )
      } else {
        tt <- t.test(mid_vals, final_vals, paired = TRUE)
        tibble(
          diff_mean = mean(mid_vals - final_vals),
          t = unname(tt$statistic),
          p = tt$p.value
        )
      }
    },
    .groups = "drop"
  )

## 3) STARS
# place star a bit above group max
star_pos <- long_plot %>%
  group_by(flash_intensity, group) %>%
  summarise(y_max = max(outcome, na.rm = TRUE), .groups = "drop") %>%
  left_join(tt_tbl, by = c("flash_intensity", "group")) %>%
  mutate(
    label = ifelse(!is.na(p) & p <= 0.05, "*", NA_character_),
    y_star = y_max * 1.05,
    x_star = ifelse(group == "control", 1.1, 1.9)  # <-- key bit
  ) %>%
  filter(!is.na(label))

## 4) plot
p <- ggplot(long_plot,
            aes(x = phase,
                y = outcome,
                fill = group)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  facet_wrap(~ flash_intensity, scales = "free_y") +
  geom_text(
    data = star_pos,
    aes(x = x_star,
        y = y_star,
        label = label),
    inherit.aes = FALSE,
    size = 6
  ) +
  labs(
    x = "Phase",
    y = "Outcome",
    fill = "Group",
    title = "Mid vs Final by Flash Intensity and Group"
  ) +
  theme_minimal()

p
getwd()





# plot
ggplot2::ggsave(
  filename = "/mnt/c/Users/zhmcc/Desktop/flash_boxplot.png",
  plot = p,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# table
write.csv(final_table,
          "/mnt/c/Users/zhmcc/Desktop/flash_ttest_table.csv",
          row.names = FALSE)

