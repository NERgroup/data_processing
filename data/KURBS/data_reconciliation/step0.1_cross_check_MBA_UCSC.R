# Reconcile MBA record coverage against the corresponding UCSC sheets.
# Results stay in the R environment; this script does not export or edit sheets.

suppressPackageStartupMessages({
  library(googlesheets4)
  library(janitor)
  library(dplyr)
  library(stringr)
  library(tibble)
})

entries <- list(
  first = list(
    MBA = "19De9iVqwSBTa7clm9qyLdgZOpEQ5i0FMBpYL35wnymE",
    UCSC = "1QyCRsJg1Ms67hdSb8kzT-qAqKs5ccG7BT6sj76FHa94"
  ),
  second = list(
    MBA = "1TlIYchfqzkrLpR_MExoTeLU6phM4s0VMIU_X9JD8Wpw",
    UCSC = "1z_OXoZSBLXZTalicFg8h1wVEEMNxngOkJbWDzT3RsvE"
  )
)

ignored_columns <- c(
  "name_of_data_enterer", "observer", "buddy", "observer_buddy"
)

is_ignored_column <- function(column) {
  column %in% ignored_columns |
    stringr::str_detect(column, "^windows_") |
    stringr::str_detect(column, "^x[0-9]+$")
}

drop_ignored_columns <- function(data) {
  ignored <- names(data)[is_ignored_column(names(data))]
  data |> select(-any_of(ignored))
}

remove_meters_only_rows <- function(data, entry, tab) {
  data_columns <- setdiff(names(data), "sheet_row")
  values <- as.matrix(data[, data_columns, drop = FALSE])
  values <- matrix(
    stringr::str_to_lower(stringr::str_trim(as.vector(values))),
    nrow = nrow(data),
    ncol = length(data_columns)
  )
  nonblank <- !is.na(values) & nzchar(values)
  meters_only <- rowSums(nonblank) > 0L &
    rowSums(nonblank & values != "meters") == 0L
  last_data_row <- max(c(0L, which(!meters_only)))
  trailing_meters_only <- meters_only & seq_len(nrow(data)) > last_data_row

  list(
    data = data[!trailing_meters_only, , drop = FALSE],
    excluded = tibble(
      entry = entry,
      tab = tab,
      sheet_row = data$sheet_row[trailing_meters_only]
    )
  )
}

remove_empty_transect_quadrat_rows <- function(data, entry, tab) {
  if (!identical(entry, "second") || !identical(tab, "quadrat_entry")) {
    return(list(data = data, excluded = tibble()))
  }

  id_columns <- c("transect", "quadrat")
  if (!all(id_columns %in% names(data))) {
    stop("Transect/quadrat columns are missing in the second MBA quadrat sheet.")
  }

  data_columns <- setdiff(names(data), c("sheet_row", id_columns))
  values <- as.matrix(data[, data_columns, drop = FALSE])
  other_data_present <- if (length(data_columns) == 0L) {
    rep(FALSE, nrow(data))
  } else {
    matrix(
      !is.na(stringr::str_trim(as.vector(values))) &
        nzchar(stringr::str_trim(as.vector(values))),
      nrow = nrow(data),
      ncol = length(data_columns)
    ) |>
      rowSums() > 0L
  }

  placeholder <- !is.na(data$transect) & !is.na(data$quadrat) &
    !other_data_present
  last_data_row <- max(c(0L, which(!placeholder)))
  trailing_placeholder <- placeholder & seq_len(nrow(data)) > last_data_row

  list(
    data = data[!trailing_placeholder, , drop = FALSE],
    excluded = tibble(
      entry = entry,
      tab = tab,
      sheet_row = data$sheet_row[trailing_placeholder],
      transect = data$transect[trailing_placeholder],
      quadrat = data$quadrat[trailing_placeholder]
    )
  )
}

remove_empty_urchin_recruit_rows <- function(data, entry, tab) {
  if (!identical(tab, "urchin_recruits")) {
    return(list(data = data, excluded = tibble()))
  }

  id_columns <- c("transect", "quadrat", "size_bin")
  if (!all(id_columns %in% names(data))) {
    stop("Transect, quadrat, or size_bin is missing in urchin_recruits.")
  }

  data_columns <- setdiff(names(data), c("sheet_row", id_columns))
  values <- as.matrix(data[, data_columns, drop = FALSE])
  other_data_present <- if (length(data_columns) == 0L) {
    rep(FALSE, nrow(data))
  } else {
    values <- matrix(
      as.vector(values),
      nrow = nrow(data),
      ncol = length(data_columns)
    )
    rowSums(
      !is.na(values) & nzchar(stringr::str_trim(values))
    ) > 0L
  }

  placeholder <- stats::complete.cases(data[, id_columns, drop = FALSE]) &
    !other_data_present
  last_data_row <- max(c(0L, which(!placeholder)))
  trailing_placeholder <- placeholder & seq_len(nrow(data)) > last_data_row

  list(
    data = data[!trailing_placeholder, , drop = FALSE],
    excluded = tibble(
      entry = entry,
      tab = tab,
      sheet_row = data$sheet_row[trailing_placeholder],
      transect = data$transect[trailing_placeholder],
      quadrat = data$quadrat[trailing_placeholder],
      size_bin = data$size_bin[trailing_placeholder]
    )
  )
}

read_sheet_data <- function(spreadsheet_id, tab) {
  data <- googlesheets4::read_sheet(
    spreadsheet_id,
    sheet = tab,
    col_types = "c"
  ) |>
    janitor::clean_names()

  source_columns <- names(data)

  data |>
    mutate(sheet_row = dplyr::row_number() + 1L) |>
    mutate(
      across(
        all_of(source_columns),
        ~ na_if(stringr::str_trim(as.character(.x)), "")
      )
    ) |>
    filter(if_any(all_of(source_columns), ~ !is.na(.x)))
}

normalize_mba_sheet <- function(data, tab, entry_name) {
  if (tab != "swath_stars" || !"predator_write_in" %in% names(data)) {
    return(list(data = data, recode_log = tibble()))
  }

  required_columns <- c("predator_write_in", "species", "count")
  if (!all(required_columns %in% names(data))) {
    stop("Required columns for the predator recode are missing in ", tab)
  }

  write_in <- stringr::str_to_lower(
    stringr::str_trim(dplyr::coalesce(data$predator_write_in, ""))
  )
  recognized <- c("crab", "cancer crab")
  unexpected <- setdiff(unique(write_in[nzchar(write_in)]), recognized)
  if (length(unexpected) > 0L) {
    stop(
      "Unexpected predator_write_in values in ", tab, ": ",
      paste(unexpected, collapse = ", ")
    )
  }

  recoded <- write_in %in% recognized
  recode_log <- tibble(
    entry = entry_name,
    tab = tab,
    sheet_row = data$sheet_row[recoded],
    original_write_in = data$predator_write_in[recoded],
    species = rep("CANC", sum(recoded)),
    count = rep("1", sum(recoded))
  )

  normalized <- data |>
    mutate(
      species = if_else(recoded, "CANC", species),
      count = if_else(recoded, "1", count)
    ) |>
    select(-predator_write_in)

  list(data = normalized, recode_log = recode_log)
}

audit_entry_columns <- function(spreadsheets, entry_name) {
  mba_tabs <- googlesheets4::sheet_names(spreadsheets$MBA)
  ucsc_tabs <- googlesheets4::sheet_names(spreadsheets$UCSC)
  mba_tabs <- mba_tabs[stringr::str_to_lower(mba_tabs) != "read me"]
  ucsc_tabs <- ucsc_tabs[stringr::str_to_lower(ucsc_tabs) != "read me"]

  mba_sheets <- stats::setNames(lapply(mba_tabs, function(tab) {
    raw_data <- read_sheet_data(spreadsheets$MBA, tab)
    normalized <- normalize_mba_sheet(raw_data, tab, entry_name)
    normalized$data <- drop_ignored_columns(normalized$data)
    meters_filter <- remove_meters_only_rows(normalized$data, entry_name, tab)
    quadrat_filter <- remove_empty_transect_quadrat_rows(
      meters_filter$data,
      entry_name,
      tab
    )
    recruit_filter <- remove_empty_urchin_recruit_rows(
      quadrat_filter$data,
      entry_name,
      tab
    )
    normalized$data <- recruit_filter$data
    normalized$excluded_meters <- meters_filter$excluded
    normalized$excluded_quadrat <- quadrat_filter$excluded
    normalized$excluded_urchin_recruits <- recruit_filter$excluded
    normalized
  }), mba_tabs)
  ucsc_sheets <- stats::setNames(lapply(intersect(mba_tabs, ucsc_tabs), function(tab) {
    read_sheet_data(spreadsheets$UCSC, tab) |>
      drop_ignored_columns()
  }), intersect(mba_tabs, ucsc_tabs))

  tab_review <- bind_rows(lapply(mba_tabs, function(tab) {
    if (!tab %in% ucsc_tabs) {
      return(tibble(
        entry = entry_name,
        tab = tab,
        status = "Sheet missing in UCSC",
        mba_column_count = NA_integer_,
        ucsc_column_count = NA_integer_,
        column_order_matches = NA
      ))
    }

    mba_columns <- setdiff(names(mba_sheets[[tab]]$data), "sheet_row")
    ucsc_columns <- setdiff(names(ucsc_sheets[[tab]]), "sheet_row")
    mba_columns <- mba_columns[!is_ignored_column(mba_columns)]
    ucsc_columns <- ucsc_columns[!is_ignored_column(ucsc_columns)]
    same_names <- setequal(mba_columns, ucsc_columns)
    same_order <- identical(mba_columns, ucsc_columns)

    tibble(
      entry = entry_name,
      tab = tab,
      status = case_when(
        !same_names ~ "Column names differ",
        !same_order ~ "Names match; order differs",
        TRUE ~ "Column names match"
      ),
      mba_column_count = length(mba_columns),
      ucsc_column_count = length(ucsc_columns),
      column_order_matches = same_order
    )
  }))

  column_differences <- bind_rows(lapply(intersect(mba_tabs, ucsc_tabs), function(tab) {
    mba_columns <- setdiff(names(mba_sheets[[tab]]$data), "sheet_row")
    ucsc_columns <- setdiff(names(ucsc_sheets[[tab]]), "sheet_row")
    mba_columns <- mba_columns[!is_ignored_column(mba_columns)]
    ucsc_columns <- ucsc_columns[!is_ignored_column(ucsc_columns)]

    bind_rows(
      tibble(side = "MBA only", column = setdiff(mba_columns, ucsc_columns)),
      tibble(side = "UCSC only", column = setdiff(ucsc_columns, mba_columns))
    ) |>
      mutate(entry = entry_name, tab = tab, .before = 1)
  }))

  list(
    tabs = tab_review,
    columns = column_differences,
    mba_sheets = lapply(mba_sheets, `[[`, "data"),
    ucsc_sheets = ucsc_sheets,
    recode_log = bind_rows(lapply(mba_sheets, `[[`, "recode_log")),
    excluded_meters = bind_rows(lapply(mba_sheets, `[[`, "excluded_meters")),
    excluded_quadrat = bind_rows(lapply(mba_sheets, `[[`, "excluded_quadrat")),
    excluded_urchin_recruits = bind_rows(lapply(mba_sheets, `[[`, "excluded_urchin_recruits")),
    ucsc_only_tabs = tibble(entry = entry_name, tab = setdiff(ucsc_tabs, mba_tabs))
  )
}

column_audits <- lapply(names(entries), function(entry_name) {
  audit_entry_columns(entries[[entry_name]], entry_name)
})
names(column_audits) <- names(entries)

tab_audit <- bind_rows(lapply(column_audits, `[[`, "tabs"))
column_audit <- bind_rows(lapply(column_audits, `[[`, "columns"))
ucsc_only_tabs <- bind_rows(lapply(column_audits, `[[`, "ucsc_only_tabs"))
normalized_mba_sheets <- lapply(column_audits, `[[`, "mba_sheets")
ucsc_sheets <- lapply(column_audits, `[[`, "ucsc_sheets")
predator_recode_log <- bind_rows(lapply(column_audits, `[[`, "recode_log"))
excluded_meters_only_rows <- bind_rows(lapply(column_audits, `[[`, "excluded_meters"))
excluded_empty_quadrat_rows <- bind_rows(lapply(column_audits, `[[`, "excluded_quadrat"))
excluded_empty_urchin_recruit_rows <- bind_rows(
  lapply(column_audits, `[[`, "excluded_urchin_recruits")
)

if (nrow(column_audit) > 0L) {
  stop("Resolve the meaningful column differences before comparing records.")
}

antijoin_results <- lapply(names(normalized_mba_sheets), function(entry) {
  stats::setNames(lapply(names(normalized_mba_sheets[[entry]]), function(tab) {
    mba <- normalized_mba_sheets[[entry]][[tab]]
    ucsc <- ucsc_sheets[[entry]][[tab]]
    columns <- setdiff(names(mba), "sheet_row")

    if (is.null(ucsc)) {
      unmatched <- mba
      ucsc_rows <- 0L
    } else {
      ucsc_columns <- setdiff(names(ucsc), "sheet_row")
      if (!setequal(columns, ucsc_columns)) {
        stop("Column names differ for ", entry, "/", tab)
      }

      unmatched <- anti_join(
        mba,
        select(ucsc, all_of(columns)),
        by = columns
      )
      ucsc_rows <- nrow(ucsc)
    }

    list(
      summary = tibble(
        entry = entry,
        tab = tab,
        mba_rows = nrow(mba),
        ucsc_rows = ucsc_rows,
        unmatched_mba_rows = nrow(unmatched)
      ),
      unmatched = mutate(unmatched, entry = entry, tab = tab, .before = 1)
    )
  }), names(normalized_mba_sheets[[entry]]))
})
names(antijoin_results) <- names(normalized_mba_sheets)

antijoin_summary <- bind_rows(lapply(antijoin_results, function(entry) {
  bind_rows(lapply(entry, `[[`, "summary"))
}))
mba_rows_not_exactly_in_ucsc <- bind_rows(lapply(antijoin_results, function(entry) {
  bind_rows(lapply(entry, `[[`, "unmatched"))
}))

tab_audit
column_audit
predator_recode_log
excluded_meters_only_rows
excluded_empty_quadrat_rows
excluded_empty_urchin_recruit_rows
ucsc_only_tabs
antijoin_summary
mba_rows_not_exactly_in_ucsc
