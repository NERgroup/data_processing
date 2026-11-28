################################################################################
# Animate Monterey logger temperatures with a moving label and summary card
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

first_day <- logger_mean_se %>%
  slice_min(measurement_date, n = 1, with_ties = FALSE)

latest_day <- logger_mean_se %>%
  slice_max(measurement_date, n = 1, with_ties = FALSE)

summary_card <- tibble(
  measurement_date = latest_day$measurement_date,
  label_y = max(
    logger_mean_se$mean_temperature_c + coalesce(logger_mean_se$se_temperature_c, 0),
    na.rm = TRUE
  ) + 0.8,
  summary_label = paste0(
    "LATEST  ", format(latest_day$measurement_date, "%b %d, %Y"),
    "\n", sprintf("%.1f°C", latest_day$mean_temperature_c),
    "\nChange since Jul 1: ",
    sprintf("%+.1f°C", latest_day$mean_temperature_c - first_day$mean_temperature_c),
    "\n", latest_day$n_deployments, " deployments contributing"
  )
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
  geom_point(
    aes(color = mean_temperature_c),
    size = 4.5,
    show.legend = FALSE
  ) +
  geom_label(
    aes(
      label = paste0(
        format(measurement_date, "%b %d"),
        "  |  ",
        sprintf("%.1f°C", mean_temperature_c)
      )
    ),
    nudge_y = 0.7,
    size = 5,
    fill = "white",
    color = "black",
    show.legend = FALSE
  ) +
  geom_label(
    data = summary_card,
    aes(x = measurement_date, y = label_y, label = summary_label),
    inherit.aes = FALSE,
    hjust = 1,
    vjust = 1,
    size = 5,
    fill = "navyblue",
    color = "white",
    show.legend = FALSE
  ) +
  labs(
    x = NULL,
    y = "Temperature (°C)",
    title = "Monterey Logger Temperatures",
    subtitle = paste0(
      "Daily mean ± 1 SE | Jul 1–",
      format(end_date, "%b %d, %Y")
    )
  ) +
  scale_x_date(
    breaks = x_axis_months,
    limits = c(start_date, end_date),
    date_labels = "%b",
    expand = expansion(mult = c(0, 0))
  ) +
  scale_color_gradient(
    low = "navyblue",
    high = "indianred",
    name = "Mean temperature (°C)"
  ) +
  theme_classic(base_size = 20) +
  theme(
    plot.title = element_text(size = 27, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 17, hjust = 0.5),
    axis.title.y = element_text(size = 18),
    axis.text = element_text(size = 16),
    legend.position = "none",
    axis.line = element_line(linewidth = 0.5),
    axis.ticks = element_line(linewidth = 0.5),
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
    "monterey_logger_temperature_summary_jul2026_to_",
    format(end_date, "%Y%m%d"),
    ".mp4"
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
  end_pause = 30,
  rewind = FALSE,
  renderer = animation_renderer
)

message("Saved animation to: ", animation_file)
