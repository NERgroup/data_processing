# KURBS double-entry reconciliation


rm(list=ls())

suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(googlesheets4)
  library(googledrive)
  library(openxlsx)
})

first_entry_id <- "1QyCRsJg1Ms67hdSb8kzT-qAqKs5ccG7BT6sj76FHa94"
second_entry_id <- "1z_OXoZSBLXZTalicFg8h1wVEEMNxngOkJbWDzT3RsvE"
reconciliation_folder_id <- "1x3fpMPRhnRoM6u8dY1jGUpaX8kKZhDUC"

reference_tabs <- c("READ ME", "VLookup_DONOTEDIT")
ignored_columns <- c(
  "name_of_data_enterer", "observer", "buddy", "observer_buddy",
  "institution"
)
mba_data_enterers <- c(
  "Emma Skoglund", "Emma Skolgund", "Isaac Torres",
  "Parker Getz", "Sofia Rivas", "CEA"
)

non_data_columns <- function(dat) {
  c(ignored_columns, names(dat)[startsWith(names(dat), "windows_")])
}

# These columns identify the observation. All other non-metadata columns are compared.
keys_by_tab <- list(
  swath_urchin = c("site", "zone", "date", "transect", "species", "size"),
  swath_kelp = c("site", "zone", "date", "transect", "species"),
  swath_stars = c("site", "zone", "date", "transect", "species", "size"),
  swath_drift = c("site", "zone", "date", "transect"),
  quadrat_entry = c("site", "zone", "survey_date", "transect", "quadrat"),
  urchin_recruits = c("site", "zone", "date", "transect", "quadrat", "size_bin"),
  line_surveys = c("site", "zone", "level", "date")
)

first_tabs <- googlesheets4::sheet_names(first_entry_id)
second_tabs <- googlesheets4::sheet_names(second_entry_id)
first_data_tabs <- setdiff(first_tabs, reference_tabs)
second_data_tabs <- setdiff(second_tabs, reference_tabs)
all_data_tabs <- union(first_data_tabs, second_data_tabs)

read_entry_tab <- function(spreadsheet_id, tab) {
  dat <- googlesheets4::read_sheet(
    spreadsheet_id,
    sheet = tab,
    col_types = "c"
  ) |>
    janitor::clean_names()

  if (!"name_of_data_enterer" %in% names(dat)) {
    dat$name_of_data_enterer <- NA_character_
  }

  source_columns <- names(dat)

  dat |>
    mutate(sheet_row = row_number() + 1L) |>
    mutate(
      across(
        all_of(source_columns),
        ~ na_if(str_trim(as.character(.x)), "")
      )
    ) |>
    mutate(
      institution = if_else(
        name_of_data_enterer %in% mba_data_enterers,
        "MBA",
        "UCSC"
      )
    ) |>
    filter(if_any(all_of(source_columns), ~ !is.na(.x)))
}

compare_entries <- function(raw, qc, keys, repeated_records = FALSE) {
  raw_columns <- setdiff(names(raw), "sheet_row")
  qc_columns <- setdiff(names(qc), "sheet_row")
  all_columns <- union(raw_columns, qc_columns)

  for (column in setdiff(all_columns, raw_columns)) raw[[column]] <- NA_character_
  for (column in setdiff(all_columns, qc_columns)) qc[[column]] <- NA_character_

  raw <- raw |> select(all_of(all_columns), sheet_row)
  qc <- qc |> select(all_of(all_columns), sheet_row)

  if (!all(keys %in% all_columns)) {
    stop("At least one configured observation key is missing from a tab.")
  }

  fields <- setdiff(all_columns, c(keys, non_data_columns(raw), "sheet_row"))

  raw <- raw |>
    mutate(key_problem = if_any(all_of(keys), is.na))
  qc <- qc |>
    mutate(key_problem = if_any(all_of(keys), is.na))

  review <- bind_rows(
    raw |>
      filter(key_problem) |>
      mutate(entry = "first", issue = "Incomplete observation key"),
    qc |>
      filter(key_problem) |>
      mutate(entry = "second", issue = "Incomplete observation key")
  )

  a <- raw |>
    filter(!key_problem) |>
    select(-key_problem)
  b <- qc |>
    filter(!key_problem) |>
    select(-key_problem)

  exact_pairs_by_institution <- c(MBA = 0L, UCSC = 0L)

  if (!repeated_records) {
    duplicate_keys <- bind_rows(
      a |>
        count(across(all_of(keys))) |>
        filter(n > 1) |>
        select(all_of(keys)),
      b |>
        count(across(all_of(keys))) |>
        filter(n > 1) |>
        select(all_of(keys))
    ) |>
      distinct()

    review <- bind_rows(
      review,
      a |>
        semi_join(duplicate_keys, by = keys) |>
        mutate(entry = "first", issue = "Duplicate observation key"),
      b |>
        semi_join(duplicate_keys, by = keys) |>
        mutate(entry = "second", issue = "Duplicate observation key")
    )

    a <- anti_join(a, duplicate_keys, by = keys)
    b <- anti_join(b, duplicate_keys, by = keys)
  } else {
    exact_columns <- c(keys, fields)

    a_exact <- a |>
      group_by(across(all_of(exact_columns))) |>
      mutate(occurrence = row_number()) |>
      ungroup()
    b_exact <- b |>
      group_by(across(all_of(exact_columns))) |>
      mutate(occurrence = row_number()) |>
      ungroup()

    exact_matches <- inner_join(
      a_exact,
      b_exact,
      by = c(exact_columns, "occurrence"),
      suffix = c("_raw", "_qc"),
      relationship = "one-to-one"
    )

    exact_matches <- exact_matches |>
      mutate(
        institution = if_else(
          coalesce(institution_raw == "MBA", FALSE) |
            coalesce(institution_qc == "MBA", FALSE),
          "MBA",
          "UCSC"
        )
      )
    exact_pairs_by_institution <- exact_pairs_by_institution +
      c(
        MBA = sum(exact_matches$institution == "MBA"),
        UCSC = sum(exact_matches$institution == "UCSC")
      )
    a <- a |> filter(!sheet_row %in% exact_matches$sheet_row_raw)
    b <- b |> filter(!sheet_row %in% exact_matches$sheet_row_qc)

    ambiguous_keys <- full_join(
      a |> count(across(all_of(keys)), name = "n_raw"),
      b |> count(across(all_of(keys)), name = "n_qc"),
      by = keys
    ) |>
      mutate(
        n_raw = replace_na(n_raw, 0L),
        n_qc = replace_na(n_qc, 0L)
      ) |>
      filter(n_raw > 0, n_qc > 0, n_raw > 1 | n_qc > 1) |>
      select(all_of(keys))

    review <- bind_rows(
      review,
      a |>
        semi_join(ambiguous_keys, by = keys) |>
        mutate(entry = "first", issue = "Ambiguous remaining repeated records"),
      b |>
        semi_join(ambiguous_keys, by = keys) |>
        mutate(entry = "second", issue = "Ambiguous remaining repeated records")
    )

    a <- anti_join(a, ambiguous_keys, by = keys)
    b <- anti_join(b, ambiguous_keys, by = keys)
  }

  joined <- full_join(
    a,
    b,
    by = keys,
    suffix = c("_raw", "_qc"),
    relationship = "one-to-one"
  ) |>
    mutate(
      status = case_when(
        is.na(sheet_row_raw) ~ "Only in second entry",
        is.na(sheet_row_qc) ~ "Only in first entry",
        TRUE ~ "Matched observation"
      ),
      institution = if_else(
        coalesce(institution_raw == "MBA", FALSE) |
          coalesce(institution_qc == "MBA", FALSE),
        "MBA",
        "UCSC"
      )
    )

  for (field in fields) {
    value_raw <- joined[[paste0(field, "_raw")]]
    value_qc <- joined[[paste0(field, "_qc")]]
    different <- coalesce(value_raw != value_qc, FALSE) |
      xor(is.na(value_raw), is.na(value_qc))

    joined[[paste0(field, "_diff")]] <- case_when(
      is.na(joined$sheet_row_raw) ~
        paste("[no row]", "≠", coalesce(value_qc, "[blank]")),
      is.na(joined$sheet_row_qc) ~
        paste(coalesce(value_raw, "[blank]"), "≠", "[no row]"),
      different ~
        paste(coalesce(value_raw, "[blank]"), "≠", coalesce(value_qc, "[blank]")),
      TRUE ~ NA_character_
    )
  }

  for (institution_name in names(exact_pairs_by_institution)) {
    exact_pairs_by_institution[[institution_name]] <-
      exact_pairs_by_institution[[institution_name]] +
      joined |>
        filter(
          institution == institution_name,
          status == "Matched observation",
          if_all(ends_with("_diff"), is.na)
        ) |>
        nrow()
  }
  exact_pairs <- sum(exact_pairs_by_institution)

  report <- joined |>
    filter(
      status != "Matched observation" |
        if_any(ends_with("_diff"), ~ !is.na(.x))
    ) |>
    mutate(
      status = if_else(
        status == "Matched observation",
        if (repeated_records) {
          "Value discrepancy: sole remaining pair"
        } else {
          "Value discrepancy"
        },
        status
      ),
      institution = if_else(
        coalesce(institution_raw == "MBA", FALSE) |
          coalesce(institution_qc == "MBA", FALSE),
        "MBA",
        "UCSC"
      ),
      resolved = ""
    ) |>
    select(
      institution, status, sheet_row_raw, sheet_row_qc,
      all_of(keys), ends_with("_diff"), resolved
    ) |>
    arrange(
      case_when(
        str_starts(status, "Value discrepancy") ~ 1L,
        status == "Only in first entry" ~ 2L,
        status == "Only in second entry" ~ 3L,
        TRUE ~ 4L
      ),
      across(all_of(keys))
    )

  review <- review |>
    select(institution, issue, entry, sheet_row, all_of(keys), all_of(fields)) |>
    arrange(across(all_of(keys)), entry, sheet_row) |>
    mutate(resolved = "")

  stopifnot(
    nrow(raw) == exact_pairs + sum(!is.na(report$sheet_row_raw)) + sum(review$entry == "first"),
    nrow(qc) == exact_pairs + sum(!is.na(report$sheet_row_qc)) + sum(review$entry == "second")
  )

  summary <- bind_rows(lapply(names(exact_pairs_by_institution), function(inst) {
    tibble(
      institution = inst,
      first_entry_rows = sum(raw$institution == inst),
      second_entry_rows = sum(qc$institution == inst),
      exact_matching_pairs = exact_pairs_by_institution[[inst]],
      discrepancy_pairs = sum(
        report$institution == inst &
          str_starts(report$status, "Value discrepancy")
      ),
      first_entry_unmatched = sum(
        report$institution == inst & report$status == "Only in first entry"
      ),
      second_entry_unmatched = sum(
        report$institution == inst & report$status == "Only in second entry"
      ),
      first_entry_review = sum(review$institution == inst & review$entry == "first"),
      second_entry_review = sum(review$institution == inst & review$entry == "second")
    )
  }))

  list(report = report, review = review, summary = summary)
}

one_sided_result <- function(dat, entry) {
  data_columns <- setdiff(names(dat), c(non_data_columns(dat), "sheet_row"))

  if (entry == "first") {
    report <- dat |>
      mutate(
        status = "Only in first entry",
        sheet_row_raw = sheet_row,
        resolved = ""
      ) |>
      select(institution, status, sheet_row_raw, all_of(data_columns), resolved) |>
      arrange(sheet_row_raw)
    summary <- bind_rows(lapply(c("MBA", "UCSC"), function(inst) {
      rows <- sum(dat$institution == inst)
      tibble(
        institution = inst,
        first_entry_rows = rows, second_entry_rows = 0L,
        exact_matching_pairs = 0L, discrepancy_pairs = 0L,
        first_entry_unmatched = rows, second_entry_unmatched = 0L,
        first_entry_review = 0L, second_entry_review = 0L
      )
    }))
  } else {
    report <- dat |>
      mutate(
        status = "Only in second entry",
        sheet_row_qc = sheet_row,
        resolved = ""
      ) |>
      select(institution, status, sheet_row_qc, all_of(data_columns), resolved) |>
      arrange(sheet_row_qc)
    summary <- bind_rows(lapply(c("MBA", "UCSC"), function(inst) {
      rows <- sum(dat$institution == inst)
      tibble(
        institution = inst,
        first_entry_rows = 0L, second_entry_rows = rows,
        exact_matching_pairs = 0L, discrepancy_pairs = 0L,
        first_entry_unmatched = 0L, second_entry_unmatched = rows,
        first_entry_review = 0L, second_entry_review = 0L
      )
    }))
  }

  list(report = report, review = tibble(), summary = summary)
}

results <- stats::setNames(
  lapply(all_data_tabs, function(tab) {
    has_first <- tab %in% first_data_tabs
    has_second <- tab %in% second_data_tabs

    if (has_first && has_second) {
      keys <- keys_by_tab[[tab]]
      if (is.null(keys)) {
        stop("Add observation keys for shared tab: ", tab)
      }

      compare_entries(
        read_entry_tab(first_entry_id, tab),
        read_entry_tab(second_entry_id, tab),
        keys = keys,
        repeated_records = identical(tab, "swath_kelp")
      )
    } else if (has_first) {
      one_sided_result(read_entry_tab(first_entry_id, tab), "first")
    } else {
      one_sided_result(read_entry_tab(second_entry_id, tab), "second")
    }
  }),
  all_data_tabs
)

reconciliation_summary <- bind_rows(lapply(names(results), function(tab) {
  mutate(results[[tab]]$summary, tab = tab, .before = 2)
}))

key_review <- bind_rows(lapply(names(results), function(tab) {
  review <- results[[tab]]$review
  if (nrow(review) == 0) return(NULL)
  mutate(review, tab = tab, .before = 2)
}))

if (is.null(key_review) || ncol(key_review) == 0) {
  key_review <- tibble(
    institution = character(), tab = character(),
    issue = character(), entry = character(),
    sheet_row = integer(), resolved = character()
  )
}

tab_presence_review <- bind_rows(
  tibble(
    tab = setdiff(first_data_tabs, second_data_tabs),
    issue = "Tab exists only in first entry"
  ),
  tibble(
    tab = setdiff(second_data_tabs, first_data_tabs),
    issue = "Tab exists only in second entry"
  )
)

report_tables <- lapply(results, `[[`, "report")
names(report_tables) <- names(results)
output_tables <- c(
  list(Summary = reconciliation_summary),
  report_tables,
  list(key_review = key_review, tab_review = tab_presence_review)
)

header_style <- openxlsx::createStyle(
  fgFill = "#24495E",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  wrapText = TRUE
)

institution_tables <- function(institution_name) {
  lapply(output_tables, function(dat) {
    if ("institution" %in% names(dat)) {
      dat <- dat |> filter(institution == institution_name)
    } else {
      dat <- dat |>
        mutate(institution = rep(institution_name, nrow(dat)), .before = 1)
    }

    dat |> rename(Institution = institution)
  })
}

build_workbook <- function(tables) {
  workbook <- openxlsx::createWorkbook()

  for (tab in names(tables)) {
    dat <- tables[[tab]]
    openxlsx::addWorksheet(workbook, tab)
    openxlsx::writeData(
      workbook, tab, dat,
      headerStyle = header_style,
      withFilter = nrow(dat) > 0
    )
    openxlsx::freezePane(workbook, tab, firstRow = TRUE)
    openxlsx::setColWidths(
      workbook, tab,
      cols = seq_len(ncol(dat)),
      widths = 22
    )

    wide_columns <- which(names(dat) %in% c("status", "issue"))
    if (length(wide_columns) > 0) {
      openxlsx::setColWidths(workbook, tab, cols = wide_columns, widths = 45)
    }
    openxlsx::setRowHeights(workbook, tab, rows = 1, heights = 42)
  }

  workbook
}

upload_reconciliation <- function(workbook, folder_id, institution_name) {
  local_file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(local_file), add = TRUE)

  openxlsx::saveWorkbook(workbook, local_file, overwrite = TRUE)

  report_name <- paste0(
    "KURBS_reconciliation_",
    institution_name,
    "_",
    format(Sys.time(), "%Y%m%d_%H%M%S"),
    ".xlsx"
  )

  googledrive::drive_upload(
    media = local_file,
    path = googledrive::as_id(folder_id),
    name = report_name,
    overwrite = FALSE
  )
}

uploaded_reports <- stats::setNames(
  lapply(c("MBA", "UCSC"), function(institution_name) {
    workbook <- build_workbook(institution_tables(institution_name))
    upload_reconciliation(
      workbook,
      reconciliation_folder_id,
      institution_name
    )
  }),
  c("MBA", "UCSC")
)
uploaded_reports
