

rm(list=ls())

################################################################################
# Import Monterey HOBO logger temperature data and metadata
################################################################################

library(tidyverse)
library(readxl)
library(googlesheets4)
library(janitor)
library(lubridate)

################################################################################
# Directories and Google Sheet
################################################################################

basedir <- "/Volumes/enhydra/data/environmental_data/monterey_temp/hobo_loggers"
rawdir <- file.path(basedir, "raw")
outputdir <- file.path(basedir, "processed")

metadata_url <- paste0(
  "https://docs.google.com/spreadsheets/d/",
  "1VHwJiFXd1Jii2wUUNA0p4q7cbgWYz0u0Ep0mSCLYpHk/",
  "edit?gid=1768009489#gid=1768009489"
)

################################################################################
# Read logger metadata
################################################################################

# Choose the Google account with access if prompted.
gs4_auth()

logger_metadata <- read_sheet(metadata_url) %>%
  clean_names()

# Inspect the metadata fields.
names(logger_metadata)
head(logger_metadata)

################################################################################
# Read matching logger workbooks
################################################################################

logger_files <- list.files(
  path = rawdir,
  pattern = "^[0-9]+_[0-9]{8}_[0-9]{8}_[0-9]{8}\\.xlsx$",
  full.names = TRUE
)

if (length(logger_files) == 0) {
  stop("No logger workbooks matched the expected filename format.")
}

logger_data <- map_dfr(logger_files, function(file) {
  file_parts <- str_match(
    basename(file),
    "^([0-9]+)_([0-9]{8})_([0-9]{8})_([0-9]{8})\\.xlsx$"
  )

  read_excel(file, sheet = "Data") %>%
    clean_names() %>%
    mutate(
      logger_serial = file_parts[2],
      deployed_date = ymd(file_parts[3]),
      retrieved_date = ymd(file_parts[4]),
      archived_date = ymd(file_parts[5]),
      source_file = basename(file),
      .before = 1
    )
})

################################################################################
# Clean metadata and join to logger measurements
################################################################################

logger_metadata_clean <- logger_metadata %>%
  mutate(
    site_number = map_chr(
      site_number,
      ~ if (length(.x) == 0 || all(is.na(.x))) NA_character_ else as.character(.x[[1]])
    ),
    logger_serial = as.character(logger_serial),
    date_logger_initiated = as.Date(
      as.character(date_logger_initiated),
      format = "%Y%m%d"
    ),
    metadata_deployed_date = as.Date(
      as.character(date_deployed),
      format = "%Y%m%d"
    ),
    metadata_retrieved_date = map_chr(
      date_retrieved,
      ~ if (length(.x) == 0 || all(is.na(.x))) NA_character_ else as.character(.x[[1]])
    ) %>% as.Date(format = "%Y%m%d"),
    metadata_archived_date = as.Date(
      as.character(date_archived),
      format = "%Y%m%d"
    ),
    notes = x17
  ) %>%
  filter(!is.na(logger_serial)) %>%
  select(-date_deployed, -date_retrieved, -date_archived, -x16, -x17)

if (anyDuplicated(logger_metadata_clean[c("logger_serial", "metadata_deployed_date")])) {
  stop("Logger metadata has duplicate serial and deployment-date keys.")
}

logger_data <- logger_data %>%
  mutate(
    timestamp_source_field = case_when(
      !is.na(date_time_pdt) ~ "date_time_pdt",
      !is.na(date_time_pst_pdt) ~ "date_time_pst_pdt",
      !is.na(date_time_pst) ~ "date_time_pst",
      !is.na(date_time_pdt_pst) ~ "date_time_pdt_pst",
      TRUE ~ NA_character_
    ),
    measurement_datetime = coalesce(
      date_time_pdt,
      date_time_pst_pdt,
      date_time_pst,
      date_time_pdt_pst
    ),
    .after = source_file
  ) %>%
  left_join(
    logger_metadata_clean,
    by = c("logger_serial", "deployed_date" = "metadata_deployed_date")
  ) %>%
  select(-starts_with("date_time_"))

# Check metadata coverage and compare filename dates with metadata dates.
logger_data %>%
  distinct(source_file, logger_serial, deployed_date, retrieved_date, archived_date,
           site_name, metadata_retrieved_date, metadata_archived_date) %>%
  summarise(
    files = n(),
    unmatched_files = sum(is.na(site_name)),
    retrieved_date_mismatches = sum(
      !is.na(metadata_retrieved_date) & retrieved_date != metadata_retrieved_date
    ),
    archived_date_mismatches = sum(
      !is.na(metadata_archived_date) & archived_date != metadata_archived_date
    )
  )

################################################################################
# Trim measurements to deployment and retrieval window
################################################################################

logger_data_window <- logger_data %>%
  mutate(
    deployment_time_defaulted = is.na(time_deployed),
    retrieval_time_defaulted = is.na(time_retrieved),
    deployment_time_used = if_else(
      deployment_time_defaulted,
      "13:00:00",
      format(time_deployed, "%H:%M:%S")
    ),
    retrieval_time_used = if_else(
      retrieval_time_defaulted,
      "09:00:00",
      format(time_retrieved, "%H:%M:%S")
    ),
    # Use UTC only as a neutral container; source values are local wall-clock times.
    deployment_datetime = as.POSIXct(
      paste(deployed_date, deployment_time_used),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    ),
    retrieval_datetime = as.POSIXct(
      paste(retrieved_date, retrieval_time_used),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )
  )

logger_data_trimmed <- logger_data_window %>%
  filter(
    !is.na(measurement_datetime),
    measurement_datetime >= deployment_datetime,
    measurement_datetime <= retrieval_datetime
  )

# Summarize trimming and default-time use.
logger_data_window %>%
  summarise(
    total_readings = n(),
    missing_datetime = sum(is.na(measurement_datetime)),
    before_deployment = sum(measurement_datetime < deployment_datetime, na.rm = TRUE),
    after_retrieval = sum(measurement_datetime > retrieval_datetime, na.rm = TRUE),
    retained_readings = nrow(logger_data_trimmed),
    files_using_deployment_default = n_distinct(source_file[deployment_time_defaulted]),
    files_using_retrieval_default = n_distinct(source_file[retrieval_time_defaulted])
  )

# Review the trimmed measurements and date coverage.
glimpse(logger_data_trimmed)
range(logger_data_trimmed$measurement_datetime, na.rm = TRUE)
table(logger_data_trimmed$logger_serial)

################################################################################
# Full time series: mean temperature and standard error
################################################################################

# Logger timestamps are not synchronized, so calculate daily means first.
logger_daily_all <- logger_data_trimmed %>%
  mutate(measurement_date = as.Date(measurement_datetime)) %>%
  group_by(measurement_date, source_file) %>%
  summarise(
    daily_mean_c = mean(temperature_c, na.rm = TRUE),
    readings = n(),
    .groups = "drop"
  )

# Each deployment contributes one daily mean, regardless of its reading count.
logger_mean_se_all <- logger_daily_all %>%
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

x_axis_months <- seq(
  floor_date(min(logger_mean_se_all$measurement_date), unit = "month"),
  floor_date(max(logger_mean_se_all$measurement_date), unit = "month"),
  by = "month"
)

ggplot(logger_mean_se_all, aes(x = measurement_date, y = mean_temperature_c)) +
  geom_ribbon(
    data = filter(logger_mean_se_all, !is.na(se_temperature_c)),
    aes(
      ymin = mean_temperature_c - se_temperature_c,
      ymax = mean_temperature_c + se_temperature_c
    ),
    alpha = 0.2
  ) +
  geom_line(linewidth = 0.7) +
  labs(
    x = "Date",
    y = "Temperature (°C)",
    title = "Mean logger temperature over time",
    subtitle = "Daily mean ± 1 SE across logger deployments"
  ) +
  scale_x_date(
    breaks = x_axis_months,
    limits = c(first(x_axis_months), max(logger_mean_se_all$measurement_date)),
    expand = expansion(mult = c(0, 0)),
    labels = function(x) {
      month_labels <- format(x, "%b")
      is_january <- which(format(x, "%m") == "01")
      month_labels[is_january] <- paste0(
        month_labels[is_january],
        "\n",
        format(x[is_january], "%Y")
      )
      month_labels
    }
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

################################################################################
# Export trimmed logger data
################################################################################

dir.create(outputdir, showWarnings = FALSE, recursive = TRUE)

csv_out <- file.path(outputdir, "monterey_hobo_logger_temperature_trimmed.csv")
rds_out <- file.path(outputdir, "monterey_hobo_logger_temperature_trimmed.rds")

write_csv(logger_data_trimmed, csv_out)
saveRDS(logger_data_trimmed, rds_out)


