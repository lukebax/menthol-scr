# Open menthol-scr.Rproj, then run this whole script.
# It creates Table 1 and the participant and age summaries for Section 01.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(flextable)
  library(officer)
})

# Category lists have labelled lines in the dictionary; explanatory prose is not parsed.
dictionary <- read_csv(
  file.path("data", "data_dictionary.csv"),
  col_types = cols(.default = col_character()),
  na = character(), name_repair = "check_unique", show_col_types = FALSE
)
stop_for_problems(dictionary)
dictionary_values <- function(field, label = "Values") {
  if (!all(c("column_name", "format_or_allowed_values") %in% names(dictionary))) {
    stop("The dictionary is missing its field-name or allowed-values column.")
  }
  definition <- dictionary$format_or_allowed_values[dictionary$column_name == field]
  if (length(definition) != 1L || is.na(definition)) {
    stop("The dictionary must contain exactly one row for ", field, ".")
  }
  prefix <- paste0(label, ": ")
  lines <- strsplit(definition, "\n", fixed = TRUE)[[1]]
  list_line <- lines[startsWith(lines, prefix)]
  if (length(list_line) != 1L) {
    stop("The dictionary needs one '", label, "' list for ", field, ".")
  }
  values <- strsplit(substring(list_line, nchar(prefix) + 1L), "; ", fixed = TRUE)[[1]]
  if (!length(values) || any(!nzchar(values)) || any(values != trimws(values)) ||
      anyDuplicated(values) || any(grepl(";", values, fixed = TRUE))) {
    stop("The dictionary contains an invalid or repeated ", label, " entry for ", field, ".")
  }
  values
}

input_path <- file.path("data", "data_extraction_form.csv")
output_dir <- file.path("outputs", "01_study_selection_and_characteristics")

studies <- read_csv(
  input_path,
  col_types = cols(.default = col_character()),
  na = character(), name_repair = "check_unique",
  show_col_types = FALSE
)
stop_for_problems(studies)

# The form has one column per dictionary field, in dictionary order.
if (!identical(names(studies), dictionary$column_name)) {
  missing_fields <- setdiff(dictionary$column_name, names(studies))
  extra_fields <- setdiff(names(studies), dictionary$column_name)
  stop(
    "Extraction form headings must match the dictionary in order.",
    if (length(missing_fields)) paste0(" Missing: ", paste(missing_fields, collapse = ", "), "."),
    if (length(extra_fields)) paste0(" Unexpected: ", paste(extra_fields, collapse = ", "), ".")
  )
}

# Check the inputs needed by this subsection.
required_columns <- c(
  "record_id", "eppi_record_id", "first_author", "publication_year", "study_design", "sample_size",
  "age_min_years", "age_max_years", "age_summary", "pain_type", "pain_contexts",
  "pharmaceutical_form", "application_site", "co_intervention", "comparator"
)
if (!all(required_columns %in% names(studies))) {
  stop("The extraction form is missing a column needed for Section 01.")
}
if (nrow(studies) == 0L) stop("The extraction form is empty.")
blank_cells <- which(is.na(studies) | trimws(as.matrix(studies)) == "", arr.ind = TRUE)
if (nrow(blank_cells)) {
  row <- blank_cells[1, "row"]
  field <- names(studies)[blank_cells[1, "col"]]
  stop("Blank ", field, " in data row ", row, " (record_id: ", studies$record_id[row], ").")
}
duplicate_ids <- unique(studies$record_id[duplicated(studies$record_id)])
if (length(duplicate_ids)) stop("Duplicate record_id: ", paste(duplicate_ids, collapse = ", "))

# Separate studies may have no EPPI record. Each real EPPI identifier belongs to one row.
eppi_ids <- studies$eppi_record_id
invalid_eppi_id <- !grepl("^([0-9]+|N/A)$", eppi_ids)
if (any(invalid_eppi_id)) {
  stop("eppi_record_id must contain digits or N/A in ",
       paste(studies$record_id[invalid_eppi_id], collapse = ", "), ".")
}
real_eppi_ids <- eppi_ids[eppi_ids != "N/A"]
duplicate_eppi_ids <- unique(real_eppi_ids[duplicated(real_eppi_ids)])
if (length(duplicate_eppi_ids)) {
  stop("Duplicate eppi_record_id: ", paste(duplicate_eppi_ids, collapse = ", "), ".")
}
if (any(!grepl("^R([0-9]{3}|[1-9][0-9]{3,})$", studies$record_id)) ||
    any(studies$record_id == "R000")) {
  stop("record_id must use R001-style study identifiers.")
}
if (any(!grepl("^[0-9]{4}$", studies$publication_year)) ||
    any(studies$first_author %in% c("NI", "N/A"))) {
  stop("Each study needs a first-author name and a four-digit publication year.")
}
# Arrange studies in dictionary design order, then alphabetically by author.
design_order <- dictionary_values("study_design")
if (any(!studies$study_design %in% design_order)) {
  stop("study_design contains an unexpected value.")
}
known_sample_sizes <- suppressWarnings(as.double(na_if(studies$sample_size, "NI")))
invalid_sample_size <- !grepl("^(0|[1-9][0-9]*|NI)$", studies$sample_size) |
  is.infinite(known_sample_sizes)
if (any(invalid_sample_size)) {
  stop("sample_size must be a non-negative whole number or NI in ",
       paste(studies$record_id[invalid_sample_size], collapse = ", "), ".")
}

# The two pain fields are independent lists. For mixed-context studies, the
# articles establish which descriptions refer to clinical pain and which to
# experimental stimuli. Match the full description, regardless of list order.
mixed_pain_origins <- tibble::tribble(
  ~record_id, ~origin, ~description,
  # Fallon (2015), pp. 2771 to 2772, sensory testing and Results.
  "R022", "Pre-existing", "Chemotherapy-induced peripheral neuropathic pain",
  "R022", "Pre-existing", "Neuropathic scar pain (most frequently post-mastectomy)",
  "R022", "Pre-existing", "Neuropathic pain due to other causes",
  "R022", "Induced", "Von Frey monofilament stimulation",
  "R022", "Induced", "Noxious pin-prick stimulation",
  # Wasner (2008), pp. 355 to 356, examination, Table 1, and thermal testing.
  "R026", "Pre-existing", "Neuropathic cold allodynia (polyneuropathy of unknown cause, diabetic polyneuropathy, post-traumatic saphenous neuralgia, postherpetic neuralgia, central poststroke pain)",
  "R026", "Pre-existing", "Ongoing neuropathic pain",
  "R026", "Induced", "Dynamic mechanical allodynia (cotton-swab brushing)",
  "R026", "Induced", "Punctate hyperalgesia (166 mN von Frey hair pressure)",
  "R026", "Induced", "Cold pain evoked by thermode cooling",
  # Davies (2002), pp. 200 to 201, case history and sensory testing.
  "R031", "Pre-existing", "Postherpetic neuralgia",
  "R031", "Induced", "Soft-brush-evoked mechanical allodynia",
  "R031", "Induced", "Von Frey hair-evoked mechanical hyperalgesia and hyperpathia",
  "R031", "Induced", "Hot pain-threshold stimuli",
  "R031", "Induced", "Cold pain-threshold stimuli"
)
origin_labels <- c("Pre-existing" = "Clinical pain", "Induced" = "Experimentally induced pain")
allowed_contexts <- dictionary_values("pain_contexts", "Contexts")

format_pain_for_table <- function(id, pain_type, pain_contexts) {
  if (pain_contexts == "NI") {
    return(paste0("Context not established: ", pain_type))
  }
  pairs <- strsplit(pain_contexts, "; ", fixed = TRUE)[[1]]
  if (anyDuplicated(pairs)) {
    stop("Repeated pain_contexts entry in ", id, ": ", pain_contexts)
  }
  origins <- sub(": .*", "", pairs)
  contexts <- sub("^[^:]+: ", "", pairs)
  if (any(!origins %in% names(origin_labels)) || any(!contexts %in% allowed_contexts)) {
    stop("Unknown pain_contexts entry in ", id, ": ", pain_contexts)
  }
  if (length(unique(origins)) == 1L) {
    return(paste0(origin_labels[origins[1]], ": ", pain_type))
  }
  descriptions <- strsplit(pain_type, "; ", fixed = TRUE)[[1]]
  checked <- mixed_pain_origins[mixed_pain_origins$record_id == id, ]
  origin <- checked$origin[match(descriptions, checked$description)]
  if (anyNA(origin) || !setequal(origin, origins)) {
    stop("Check the article and update the Table 1 clinical and experimental ",
         "assignments for ", id, ". Descriptions: ", pain_type)
  }
  groups <- vapply(names(origin_labels), function(group) {
    paste0(origin_labels[group], ": ", paste(descriptions[origin == group], collapse = "; "))
  }, character(1))
  paste(groups, collapse = "\n")
}

# Keep one line per regimen. Retain the role/type if the source description
# is missing or if otherwise identical descriptions denote different profiles.
format_comparator_for_table <- function(cell) {
  profiles <- strsplit(cell, "; ", fixed = TRUE)[[1]]
  descriptions <- sub(" \\[(Therapeutic|Control): [^]]+\\]$", "", profiles)
  needs_label <- descriptions == "NI" | startsWith(descriptions, "NI (") | duplicated(descriptions) |
    duplicated(descriptions, fromLast = TRUE)
  descriptions[needs_label] <- profiles[needs_label]

  # A common terminal dose and frequency can be printed once only when each
  # regimen explicitly gives the same complete clause (Lai, pp. 647 to 649).
  dose_clause <- ", ([0-9]+(\\.[0-9]+)? (g|mg|mL) (once|twice|three times|four times) daily)$"
  if (length(descriptions) > 1L && all(grepl(dose_clause, descriptions))) {
    shared_doses <- sub(paste0(".*", dose_clause), "\\1", descriptions)
    if (length(unique(shared_doses)) == 1L) {
      descriptions <- c(paste0("Each listed regimen: ", shared_doses[1]),
                        sub(dose_clause, "", descriptions))
    }
  }
  paste(descriptions, collapse = "\n")
}

# Add the record ID only when author and year alone would be ambiguous.
study_labels <- paste0(studies$first_author, " (", studies$publication_year, ")")
duplicate_labels <- duplicated(study_labels) | duplicated(study_labels, fromLast = TRUE)
study_labels[duplicate_labels] <- paste0(
  study_labels[duplicate_labels], " [", studies$record_id[duplicate_labels], "]"
)
table_1 <- studies |>
  mutate(
    study = study_labels,
    design_order = match(study_design, design_order)
  ) |>
  arrange(
    design_order,
    tolower(first_author),
    publication_year,
    record_id
  ) |>
  transmute(
    study,
    study_design,
    sample_size,
    pain_type = mapply(format_pain_for_table, record_id, pain_type, pain_contexts,
                       USE.NAMES = FALSE),
    pharmaceutical_form,
    application_site,
    co_intervention = gsub("; ", "\n", co_intervention, fixed = TRUE),
    comparator = vapply(comparator, format_comparator_for_table, character(1),
                        USE.NAMES = FALSE)
  )

# Baseline ages come from whole-population endpoints and, where coverage was
# incomplete, the four documented opening statements defined in the dictionary.
# Means, quartiles, eligibility limits, and population sizes in prose are not ages
# observed at an extreme.
check_age_rows <- function(problem, message) {
  ids <- studies$record_id[which(problem)]
  if (length(ids)) stop(message, " Check ", paste(ids, collapse = ", "), ".")
}

whole_population_age <- function(field) {
  text <- studies[[field]]
  age <- suppressWarnings(as.double(na_if(text, "NI")))
  check_age_rows(text != "NI" & (!is.finite(age) | age < 0),
                 paste(field, "must be a non-negative number or NI."))
  age
}
whole_min <- whole_population_age("age_min_years")
whole_max <- whole_population_age("age_max_years")
check_age_rows(whole_min > whole_max, "Whole-population age limits are reversed.")

# Only the first sentence can supply a subset range, a single bound, or an
# individual age. The remainder of age_summary retains the population and its details.
age_number <- "(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)"
sentence_end <- " years\\.(?=\\s|$)"
range_match <- stringr::str_match(studies$age_summary, paste0(
  "^Documented ages: (", age_number, ") to (", age_number, ")", sentence_end
))
single_match <- stringr::str_match(studies$age_summary, paste0(
  "^Documented (minimum|maximum|individual age): (", age_number, ")", sentence_end
))
age_opening <- grepl("^documented\\s+(ages?|minimum|maximum|individual age)\\s*[:0-9.]",
                     studies$age_summary, ignore.case = TRUE, perl = TRUE)
check_age_rows(studies$age_summary == "N/A", "Use NI for an unavailable age_summary.")
check_age_rows(age_opening & is.na(range_match[, 1]) & is.na(single_match[, 1]),
               "Unrecognised documented-age opening in age_summary.")

subset_min <- as.double(range_match[, 2])
subset_max <- as.double(range_match[, 3])
single_age <- as.double(single_match[, 3])
lower <- single_match[, 2] %in% c("minimum", "individual age")
upper <- single_match[, 2] %in% c("maximum", "individual age")
subset_min[lower] <- single_age[lower]
subset_max[upper] <- single_age[upper]
check_age_rows(is.infinite(subset_min) | is.infinite(subset_max) | subset_min > subset_max,
               "Check the documented ages in age_summary for a reversed or non-finite value.")
check_age_rows(whole_min > pmin(subset_min, subset_max, na.rm = TRUE) |
               whole_max < pmax(subset_min, subset_max, na.rm = TRUE),
               "A documented subset age falls outside a whole-population age limit.")

# Each endpoint is eligible on its own. A single individual's age can contribute
# to either extreme. Count each study once, including studies with both sources.
documented_min <- pmin(whole_min, subset_min, na.rm = TRUE)
documented_max <- pmax(whole_max, subset_max, na.rm = TRUE)
has_documented_age <- !is.na(documented_min) | !is.na(documented_max)
youngest_age <- if (any(!is.na(documented_min))) min(documented_min, na.rm = TRUE) else NA_real_
oldest_age <- if (any(!is.na(documented_max))) max(documented_max, na.rm = TRUE) else NA_real_

study_ids <- function(selected) {
  ids <- sort(studies$record_id[which(selected)])
  if (length(ids)) paste(ids, collapse = "; ") else "NI"
}

# A reported maximum is an observed age, as is a reported minimum. If one of
# those ages contradicts a direction-specific headline, review the underlying
# study evidence before describing either figure as an extreme.
younger_than_minimum <- pmin(whole_max, subset_max, na.rm = TRUE) < youngest_age
older_than_maximum <- pmax(whole_min, subset_min, na.rm = TRUE) > oldest_age
if (any(younger_than_minimum, na.rm = TRUE) || any(older_than_maximum, na.rm = TRUE)) {
  stop(
    "Review the direction-specific age endpoints before reporting the youngest and oldest ages.",
    if (any(younger_than_minimum, na.rm = TRUE)) {
      paste0(" A documented maximum in ", study_ids(younger_than_minimum),
             " is younger than the lowest documented minimum (", youngest_age, " years).")
    },
    if (any(older_than_maximum, na.rm = TRUE)) {
      paste0(" A documented minimum in ", study_ids(older_than_maximum),
             " is older than the highest documented maximum (", oldest_age, " years).")
    }
  )
}

# The participant sum uses exact study sizes only. If all sizes are unknown,
# the total is unknown. A verified lower bound for treatment starts is separate.
has_size <- !is.na(known_sample_sizes)
results <- c(
  included_studies = nrow(studies),
  numeric_sample_size_studies = sum(has_size),
  missing_sample_size_studies = sum(!has_size),
  participants_in_studies_with_known_sizes = if (any(has_size)) sum(known_sample_sizes[has_size]) else "NI",
  studies_with_any_baseline_age_information = sum(studies$age_summary != "NI" | has_documented_age),
  studies_with_both_whole_population_age_bounds = sum(!is.na(whole_min) & !is.na(whole_max)),
  studies_with_only_whole_population_age_minimum = sum(!is.na(whole_min) & is.na(whole_max)),
  studies_with_only_whole_population_age_maximum = sum(is.na(whole_min) & !is.na(whole_max)),
  studies_with_neither_whole_population_age_bound = sum(is.na(whole_min) & is.na(whole_max)),
  studies_contributing_documented_ages = sum(has_documented_age),
  documented_age_study_ids = study_ids(has_documented_age),
  youngest_documented_age_years = coalesce(as.character(youngest_age), "NI"),
  youngest_documented_age_study_ids = study_ids(documented_min == youngest_age),
  oldest_documented_age_years = coalesce(as.character(oldest_age), "NI"),
  oldest_documented_age_study_ids = study_ids(documented_max == oldest_age)
)
in_text_results <- tibble(result = names(results), value = unname(results))

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(table_1, file.path(output_dir, "table_1_study_characteristics.csv"))
write_csv(in_text_results, file.path(output_dir, "in_text_results.csv"))

# Format a manuscript-usable landscape Word version of the same table.
table_word <- flextable(table_1) |>
  set_header_labels(
    study = "Study",
    study_design = "Study design",
    sample_size = "Sample size",
    pain_type = "Pain assessed",
    pharmaceutical_form = "Pharmaceutical form",
    application_site = "Application site",
    co_intervention = "Co-intervention",
    comparator = "Comparator"
  ) |>
  theme_vanilla() |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = 8, part = "all") |>
  padding(padding = 2, part = "all") |>
  bg(bg = "#1F4E78", part = "header") |>
  color(color = "white", part = "header") |>
  bold(part = "header") |>
  valign(valign = "top", part = "body") |>
  width(j = "study", width = 0.9) |>
  width(j = "study_design", width = 0.7) |>
  width(j = "sample_size", width = 0.7) |>
  width(j = "pain_type", width = 1.7) |>
  width(j = "pharmaceutical_form", width = 1.05) |>
  width(j = "application_site", width = 0.95) |>
  width(j = "co_intervention", width = 2.15) |>
  width(j = "comparator", width = 2.65) |>
  add_footer_lines(
    values = paste("NI = no information identified. N/A = not applicable.",
                   "Clinical pain includes pain assessed in prevention studies.",
                   "Co-interventions were shared in at least one eligible comparison.")
  ) |>
  set_caption(caption = "Table 1. Study characteristics") |>
  set_table_properties(
    layout = "fixed",
    opts_word = list(split = FALSE, repeat_headers = TRUE)
  )

landscape_page <- prop_section(
  page_size = page_size(orient = "landscape"),
  page_margins = page_mar(top = 0.35, bottom = 0.35, left = 0.4, right = 0.4)
)

save_as_docx(
  values = list(table_word),
  path = file.path(output_dir, "table_1_study_characteristics.docx"),
  pr_section = landscape_page
)

message("Section 01 outputs written to: ", output_dir)
