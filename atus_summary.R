library(tidyverse)
library(rlang)

setwd("/home/rstudio/atus")
load("Data/atus.rda")

df <- atus |>
  filter(category == "Childcare")

# 1. Calculate Summary Statistics
stats <- df |>
  summarise(
    Count = sum(!is.na(hours)),
    Mean = mean(hours, na.rm = TRUE),
    SD = sd(hours, na.rm = TRUE),
    Min = min(hours, na.rm = TRUE),
    P25 = quantile(hours, 0.25, na.rm = TRUE),
    Median = median(hours, na.rm = TRUE),
    P75 = quantile(hours, 0.75, na.rm = TRUE),
    P98 = quantile(hours, 0.98, na.rm = TRUE),
    Max = max(hours, na.rm = TRUE),
    Missing = sum(is.na(hours))
  )

summarize_and_plot <- function(atus, target_category) {
  
  df <- atus |>
    filter(category == target_category)
  
  if (target_category == "Childcare") {
    
    df <- df |>
      filter(n_child > 0)
    
    }
  
  
  # 1. Calculate Summary Statistics
  stats <- df |>
    summarise(
      Count = sum(!is.na(hours)),
      Mean = mean(hours, na.rm = TRUE),
      SD = sd(hours, na.rm = TRUE),
      Min = min(hours, na.rm = TRUE),
      P25 = quantile(hours, 0.25, na.rm = TRUE),
      Median = median(hours, na.rm = TRUE),
      P75 = quantile(hours, 0.75, na.rm = TRUE),
      P98 = quantile(hours, 0.98, na.rm = TRUE),
      Max = max(hours, na.rm = TRUE),
      Missing = sum(is.na(hours))
    )
  
  print(paste("Summary Statistics for:" , target_category))
  print(stats)
  
  # 2. Extract specific values for the plot lines
  v_mean <- stats$Mean
  v_med <- stats$Median
  v_p25 <- stats$P25
  v_p75 <- stats$P75
  v_p98 <- stats$P98
  v_sd <- stats$SD
  
  
  # 3. Generate the Annotated ggplot
  p <- ggplot(df, aes(x = hours)) +
    # Histogram with density scaling
    geom_histogram(aes(y = after_stat(density)), bins = 30, 
                   fill = "lightgray", color = "white", alpha = 0.8) +
    # Density overlay
    geom_density(color = "darkgray", linewidth = 1) +
    
    # Annotation lines
    geom_vline(aes(xintercept = v_mean, color = "Mean"), linetype = "dashed", linewidth = 1) +
    geom_vline(aes(xintercept = v_med, color = "Median"), linetype = "solid", linewidth = 1) +
    geom_vline(aes(xintercept = v_p25, color = "25th & 75th Percentiles"), linetype = "dotted", linewidth = 1) +
    geom_vline(aes(xintercept = v_p75, color = "25th & 75th Percentiles"), linetype = "dotted", linewidth = 1) +
    
    # Custom color mapping for the legend
    scale_color_manual(
      name = "Legend",
      values = c(
        "Mean" = "red", 
        "Median" = "blue", 
        "25th & 75th Percentiles" = "purple"
      )
    ) +
    theme_minimal() +
    labs(
      title = paste("Distribution of", target_category),
      subtitle = paste("Mean:", round(v_mean, 2), "| Median:", round(v_med, 2), "| P25:", round(v_p25, 2), "| P75:", round(v_p75, 2), "| SD:", round(v_sd, 2)),
      x = target_category,
      y = "Density"
    ) +
    theme(legend.position = "bottom") +
    coord_cartesian(xlim = c(NA, v_p98)) 
  
  print(p)
  
  # Invisibly return the stats and plot object in case you want to save them
  return(invisible(list(Statistics = stats, Plot = p)))
}

summarize_and_plot(atus, "Childcare")
summarize_and_plot(atus, "Errands")
summarize_and_plot(atus, "Inside Housework")
summarize_and_plot(atus, "Maintenance")
summarize_and_plot(atus, "Adultcare")

demographics <- atus |>
  select(hhid, married, n_child, n_other, youngest, in_school, status, age, sex, has_pet, homeowner, work_and_studies_hours) |>
  unique()

demographics$sex <- ifelse(demographics$sex == "male", 1, 0)
mean(demographics$married)
sd(demographics$married)

mean(demographics$n_child)
sd(demographics$n_child)

mean(demographics$in_school)
sd(demographics$in_school)

mean(demographics$age)
sd(demographics$age)

mean(demographics$sex)
sd(demographics$sex)

mean(demographics$youngest)
sd(demographics$youngest)

mean(demographics$has_pet)
sd(demographics$has_pet)

mean(demographics$homeowner)
sd(demographics$homeowner)

mean(demographics$n_other)
sd(demographics$n_other)

summary(demographics$work_and_studies_hours)
sd(demographics$work_and_studies_hours)
