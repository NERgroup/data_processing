################################################################################
# Animate Monterey logger temperatures for an Instagram feed post
################################################################################

library(tidyverse)
library(lubridate)
library(gganimate)

if (!requireNamespace("av", quietly = TRUE)) {
  stop("MP4 rendering requires the av package. Install it with install.packages(\"av\") and rerun.")
}

################################################################################
# Paths and input data
################################################################################

basedir <- "/Volumes/enhydra/data/environmental_data/monterey_temp/hobo_loggers"
processed_dir <- file.path(basedir, "processed")
data_file <- file.path(
  processed_dir,
  "monterey_hobo_logger_temperature_trimmed.rds"
)

if (!file.exists(data_file)) {
  stop("Could not find the trimmed logger RDS file: ", data_file)
}

logger_data <- readRDS(data_file)

################################################################################
# Select July 2026 through the latest date available
################################################################################

start_date <- as.Date("2026-07-01")
last_data_date <- max(as.Date(logger_data$measurement_datetime), na.rm = TRUE)
end_date <- min(Sys.Date(), last_data_date)

logger_recent <- logger_data %>%
  mutate(measurement_date = as.Date(measurement_datetime)) %>%
  filter(
    measurement_date >= start_date,
    measurement_date <= end_date
  )

if (nrow(logger_recent) == 0) {
  stop("No logger observations found between ", start_date, " and ", end_date, ".")
}

################################################################################
# Calculate daily deployment means and the across-deployment mean ± SE
################################################################################

logger_daily <- logger_recent %>%
  group_by(measurement_date, source_file) %>%
  summarise(
    daily_mean_c = mean(temperature_c, na.rm = TRUE),
    readings = n(),
    .groups = "drop"
  )

logger_mean_se <- logger_daily %>%
  group_by(measurement_date) %>%
  summarise(
    mean_temperature_c = mean(daily_mean_c, na.rm = TRUE),
    n_deployments = n(),
    se_temperature_c = if_else(
      n_deployments > 1,
      sd(daily_mean_c, na.rm = TRUE) / sqrt(n_deployments),
      NA_real_
    ),
    .groups = "drop"
  )

november_start <- as.Date("2026-11-01")
last_pre_november_date <- max(
  logger_mean_se$measurement_date[
    logger_mean_se$measurement_date < november_start
  ]
)

november_line <- logger_mean_se %>%
  filter(
    measurement_date == last_pre_november_date |
      (measurement_date >= november_start &
        measurement_date < as.Date("2026-12-01"))
  )

monthly_means <- logger_mean_se %>%
  mutate(month_start = floor_date(measurement_date, unit = "month")) %>%
  group_by(month_start) %>%
  summarise(
    measurement_date = max(measurement_date),
    monthly_mean_c = mean(mean_temperature_c, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    month_label = if_else(
      month_start == floor_date(end_date, unit = "month") &
        end_date < ceiling_date(end_date, unit = "month") - days(1),
      paste0(format(month_start, "%b"), " to date"),
      format(month_start, "%b")
    ),
    callout_label = sprintf(
      "%s  %.1f °C  |  %.1f °F",
      month_label,
      monthly_mean_c,
      monthly_mean_c * 9 / 5 + 32
    ),
    group = as.character(month_start)
  )

plot_y_min <- min(
  c(
    logger_mean_se$mean_temperature_c,
    logger_mean_se$mean_temperature_c - logger_mean_se$se_temperature_c
  ),
  na.rm = TRUE
)
plot_y_max <- max(
  c(
    logger_mean_se$mean_temperature_c,
    logger_mean_se$mean_temperature_c + logger_mean_se$se_temperature_c
  ),
  na.rm = TRUE
)
plot_y_range <- plot_y_max - plot_y_min
if (plot_y_range == 0) plot_y_range <- 1

card_row_spacing <- plot_y_range * 0.055
card_x_min <- start_date + 5
card_y_top <- plot_y_max + card_row_spacing * (nrow(monthly_means) + 1.9)

monthly_means <- monthly_means %>%
  mutate(
    card_x = card_x_min + 3,
    card_y = plot_y_max +
      card_row_spacing * (nrow(monthly_means) - row_number() + 1.1)
  )

card_heading <- tibble(
  measurement_date = start_date,
  group = "monthly-card-heading",
  x = card_x_min + 3,
  y = plot_y_max + card_row_spacing * (nrow(monthly_means) + 1.45),
  label = "MONTHLY MEAN"
)

################################################################################
# Build the portrait Instagram animation
################################################################################

x_axis_months <- seq(
  floor_date(start_date, unit = "month"),
  floor_date(end_date, unit = "month"),
  by = "month"
)

animation_plot <- ggplot(
  logger_mean_se,
  aes(x = measurement_date, y = mean_temperature_c, group = 1)
) +
  geom_ribbon(
    data = filter(logger_mean_se, !is.na(se_temperature_c)),
    aes(
      ymin = mean_temperature_c - se_temperature_c,
      ymax = mean_temperature_c + se_temperature_c,
      group = 1
    ),
    stat = "identity",
    alpha = 0.2
  ) +
  geom_line(aes(color = mean_temperature_c), linewidth = 2) +
  geom_line(
    data = november_line,
    aes(color = mean_temperature_c),
    linewidth = 3.2
  ) +
  geom_text(
    data = card_heading,
    aes(x = x, y = y, label = label, group = group),
    inherit.aes = FALSE,
    hjust = 0,
    fontface = "bold",
    color = "white",
    size = 4
  ) +
  geom_text(
    data = monthly_means,
    aes(
      x = card_x,
      y = card_y,
      label = callout_label,
      color = monthly_mean_c,
      group = group
    ),
    inherit.aes = FALSE,
    hjust = 0,
    size = 4.8
  ) +
  labs(
    x = NULL,
    y = "Temperature (°C)",
    title = "Temperature at ~12 meters depth,\nMonterey CA",
    subtitle = paste0(
      "Daily mean ± 1 SE | Jul 1–",
      format(end_date, "%b %d, %Y")
    ),
    caption = "Data availability: Nearshore Ecology Research Group and Monterey Bay Aquarium"
  ) +
  scale_x_date(
    breaks = x_axis_months,
    limits = c(start_date, end_date),
    date_labels = "%b",
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    limits = c(
      plot_y_min - plot_y_range * 0.05,
      card_y_top + card_row_spacing * 0.45
    ),
    sec.axis = sec_axis(
      ~ . * 9 / 5 + 32,
      name = "Temperature (°F)"
    )
  ) +
  scale_color_gradient(
    low = "deepskyblue",
    high = "indianred",
    name = "Mean temperature (°C)"
  ) +
  theme_classic(base_size = 20) +
  theme(
    plot.background = element_rect(fill = "black", color = "black"),
    panel.background = element_rect(fill = "black", color = "black"),
    plot.title = element_text(size = 27, face = "bold", hjust = 0.5, color = "white"),
    plot.subtitle = element_text(size = 17, hjust = 0.5, color = "white"),
    plot.caption = element_text(size = 11, hjust = 0.5, color = "grey80"),
    axis.title.y = element_text(size = 18, color = "white"),
    axis.title.y.right = element_text(size = 18, color = "white"),
    axis.text = element_text(size = 16, color = "white"),
    legend.position = "none",
    axis.line = element_line(linewidth = 0.5, color = "white"),
    axis.ticks = element_line(linewidth = 0.5, color = "white"),
    axis.ticks.length = grid::unit(0.15, "cm"),
    plot.margin = margin(60, 60, 60, 60)
  ) +
  transition_reveal(measurement_date)

################################################################################
# Render animation
################################################################################

animation_file <- file.path(
  processed_dir,
  paste0(
    "monterey_logger_temperature_jul2026_to_",
    format(end_date, "%Y%m%d"),
    "_black.mp4"
  )
)

animation_renderer <- av_renderer(file = animation_file)

animation <- animate(
  animation_plot,
  nframes = 150,
  fps = 15,
  width = 1080,
  height = 1350,
  units = "px",
  res = 150,
  end_pause = 10,
  rewind = FALSE,
  renderer = animation_renderer
)

message("Saved animation to: ", animation_file)
