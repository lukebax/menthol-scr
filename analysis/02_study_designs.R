# Open menthol-scr.Rproj, then run this whole script.
# It creates Figure 2 and the in-text results for Section 02.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(patchwork)
})

# Category lists have labelled lines in the dictionary; explanatory prose is not parsed.
dictionary <- read_csv(
  file.path("data", "data_dictionary.csv"),
  col_types = cols(.default = col_character()),
  name_repair = "check_unique",
  na = character(), show_col_types = FALSE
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
output_dir <- file.path("outputs", "02_study_designs")

studies <- read_csv(
  input_path,
  col_types = cols(.default = col_character()),
  name_repair = "check_unique",
  na = character(),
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
  "record_id", "eppi_record_id", "first_author", "publication_year", "study_design",
  "pain_contexts", "pain_measurements", "participant_sex"
)
if (!all(required_columns %in% names(studies))) {
  stop("The extraction form is missing a column needed for Section 02.")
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

allowed_designs <- dictionary_values("study_design")
sex_levels <- dictionary_values("participant_sex")
sex_legend_order <- c("Mixed", "Male", "Female", "NI")
invalid_design <- !studies$study_design %in% allowed_designs
if (any(invalid_design)) {
  stop("Unrecognised study_design for ", paste(studies$record_id[invalid_design], collapse = ", "), ".")
}
if (any(!studies$participant_sex %in% sex_levels)) {
  stop("participant_sex contains an unexpected value.")
}

allowed_origins <- dictionary_values("pain_contexts", "Origins")
allowed_contexts <- dictionary_values("pain_contexts", "Contexts")
allowed_methods <- dictionary_values("pain_measurements", "Methods")
if (!setequal(allowed_origins, c("Induced", "Pre-existing")) ||
    !setequal(sex_levels, sex_legend_order)) {
  stop("The pain-origin or sex categories have changed; update the Section 02 figure panels and legend.")
}

context_pairs <- studies |>
  select(record_id, participant_sex, pain_contexts) |>
  separate_longer_delim(pain_contexts, delim = "; ") |>
  rename(context_pair = pain_contexts)

measurement_pairs <- studies |>
  select(record_id, pain_measurements) |>
  separate_longer_delim(pain_measurements, delim = "; ") |>
  rename(measurement_pair = pain_measurements)

if (
  any(str_detect(studies$pain_contexts, "(^|; )NI(; |$)") & studies$pain_contexts != "NI") ||
  any(context_pairs$context_pair != "NI" &
        !str_detect(context_pairs$context_pair, "^[^:;]+: [^:;]+$")) ||
  any(str_ends(context_pairs$context_pair, ": NI")) ||
  anyDuplicated(paste(context_pairs$record_id, context_pairs$context_pair, sep = "\r"))
) {
  stop("pain_contexts contains an invalid or repeated pair.")
}
if (
  any(
    str_detect(studies$pain_measurements, "(^|; )NI(; |$)") &
      studies$pain_measurements != "NI"
  ) ||
  any(measurement_pairs$measurement_pair != "NI" &
        !str_detect(measurement_pairs$measurement_pair, "^[^:;]+: [^:;]+$")) ||
  any(str_detect(measurement_pairs$measurement_pair, "^(NI|N/A): ")) ||
  anyDuplicated(paste(measurement_pairs$record_id, measurement_pairs$measurement_pair, sep = "\r"))
) {
  stop("pain_measurements contains an invalid or repeated pair.")
}

if (any(context_pairs$context_pair != "NI" &
        (!str_remove(context_pairs$context_pair, ": .+$") %in% allowed_origins |
         !str_remove(context_pairs$context_pair, "^[^:]+: ") %in% allowed_contexts))) {
  stop("pain_contexts contains a label absent from the dictionary.")
}
if (any(measurement_pairs$measurement_pair != "NI" &
        !str_remove(measurement_pairs$measurement_pair, "^[^:]+: ") %in% allowed_methods)) {
  stop("pain_measurements contains a label absent from the dictionary.")
}

# Split the paired cells in memory. Method NI is retained here for type counts.
contexts <- context_pairs |>
  filter(context_pair != "NI") |>
  separate_wider_delim(
    context_pair,
    delim = ": ",
    names = c("pain_origin", "pain_context")
  )

measurements <- measurement_pairs |>
  filter(measurement_pair != "NI") |>
  separate_wider_delim(
    measurement_pair,
    delim = ": ",
    names = c("measurement_type", "measurement_method")
  )

method_memberships <- measurements |>
  filter(measurement_method != "NI") |>
  distinct(record_id, measurement_method)

context_memberships <- contexts |>
  distinct(record_id, pain_origin, pain_context, participant_sex)

induced_ids <- context_memberships |>
  filter(pain_origin == "Induced") |>
  pull(record_id) |>
  unique()
clinical_ids <- context_memberships |>
  filter(pain_origin == "Pre-existing") |>
  pull(record_id) |>
  unique()

# Derive the summaries once so the figure and text use the same counts.
design_counts <- studies |>
  count(study_design = factor(study_design, levels = allowed_designs),
        name = "studies", .drop = FALSE) |>
  mutate(study_design = as.character(study_design))
if (sum(design_counts$studies) != nrow(studies)) {
  stop("The study design counts must account for every included study once.")
}

# Keep a stable output name for each design, including categories with zero studies.
design_result_names <- design_counts$study_design |>
  str_to_lower() |>
  str_replace_all("[^a-z0-9]+", "_") |>
  str_remove("_$") |>
  paste0("_studies")
design_result_names[design_counts$study_design == "Parallel groups"] <- "parallel_group_studies"
design_result_names[design_counts$study_design == "NI"] <- "unknown_design_studies"
design_plot_data <- design_counts |>
  filter(studies > 0L) |>
  arrange(desc(studies), study_design, .locale = "en") |>
  mutate(study_design = factor(study_design, levels = rev(study_design)))

method_counts <- method_memberships |>
  count(measurement_method, name = "studies") |>
  arrange(desc(studies), measurement_method, .locale = "en") |>
  mutate(
    measurement_method = factor(
      measurement_method,
      levels = rev(measurement_method)
    )
  )

context_by_sex <- context_memberships |>
  count(pain_origin, pain_context, participant_sex, name = "studies")

context_totals <- context_memberships |>
  count(pain_origin, pain_context, name = "studies")

induced_order <- context_totals |>
  filter(pain_origin == "Induced") |>
  arrange(desc(studies), pain_context, .locale = "en") |>
  pull(pain_context)

clinical_order <- context_totals |>
  filter(pain_origin == "Pre-existing") |>
  arrange(desc(studies), pain_context, .locale = "en") |>
  pull(pain_context)

induced_counts <- context_by_sex |>
  filter(pain_origin == "Induced") |>
  mutate(
    pain_context = factor(pain_context, levels = rev(induced_order)),
    participant_sex = factor(participant_sex, levels = sex_levels)
  )

clinical_counts <- context_by_sex |>
  filter(pain_origin == "Pre-existing") |>
  mutate(
    pain_context = factor(pain_context, levels = rev(clinical_order)),
    participant_sex = factor(participant_sex, levels = sex_levels)
  )

vas_ids <- method_memberships |>
  filter(measurement_method == "VAS") |>
  pull(record_id) |>
  unique()

nrs_ids <- method_memberships |>
  filter(measurement_method == "NRS") |>
  pull(record_id) |>
  unique()

intensity_ids <- measurements |>
  filter(measurement_type == "Intensity") |>
  pull(record_id) |>
  unique()

threshold_ids <- measurements |>
  filter(measurement_type == "Threshold") |>
  pull(record_id) |>
  unique()

# Match Table 1 when two included studies share the same author and year.
study_labels <- paste0(studies$first_author, " (", studies$publication_year, ")")
duplicate_labels <- duplicated(study_labels) | duplicated(study_labels, fromLast = TRUE)
study_labels[duplicate_labels] <- paste0(
  study_labels[duplicate_labels], " [", studies$record_id[duplicate_labels], "]"
)
threshold_labels <- studies |>
  mutate(label = study_labels) |>
  filter(record_id %in% threshold_ids) |>
  arrange(first_author, publication_year, record_id, .locale = "en") |>
  pull(label) |>
  str_c(collapse = "; ")

if (length(threshold_ids) == 0L) threshold_labels <- "None"

induced_totals <- context_totals |>
  filter(pain_origin == "Induced")
clinical_totals <- context_totals |>
  filter(pain_origin == "Pre-existing")

most_common_induced <- induced_totals |>
  slice_max(studies, n = 1, with_ties = TRUE) |>
  arrange(pain_context, .locale = "en")
most_common_clinical <- clinical_totals |>
  slice_max(studies, n = 1, with_ties = TRUE) |>
  arrange(pain_context, .locale = "en")

in_text_results <- tibble::enframe(c(
  included_studies = nrow(studies),
  setNames(design_counts$studies, design_result_names),
  distinct_pain_measurement_methods = n_distinct(method_memberships$measurement_method),
  vas_studies = length(vas_ids),
  nrs_studies = length(nrs_ids),
  vas_or_nrs_studies = length(union(vas_ids, nrs_ids)),
  vas_or_nrs_percent = round(100 * length(union(vas_ids, nrs_ids)) / nrow(studies)),
  intensity_assessment_studies = length(intensity_ids),
  threshold_assessment_studies = length(threshold_ids),
  intensity_and_threshold_studies = length(intersect(intensity_ids, threshold_ids)),
  threshold_assessment_study_labels = threshold_labels,
  induced_pain_studies = length(induced_ids),
  clinical_pain_studies = length(clinical_ids),
  induced_and_clinical_pain_studies = length(intersect(induced_ids, clinical_ids)),
  most_common_induced_context = if (nrow(most_common_induced)) {
    str_c(most_common_induced$pain_context, collapse = "; ")
  } else "N/A",
  most_common_induced_context_studies = if (nrow(most_common_induced)) first(most_common_induced$studies) else "N/A",
  most_common_clinical_context = if (nrow(most_common_clinical)) {
    str_c(most_common_clinical$pain_context, collapse = "; ")
  } else "N/A",
  most_common_clinical_context_studies = if (nrow(most_common_clinical)) first(most_common_clinical$studies) else "N/A"
), name = "result", value = "value")

if (
  anyDuplicated(in_text_results$result) ||
  any(is.na(in_text_results$value)) ||
  any(in_text_results$value == "")
) {
  stop("The Section 02 in-text output is incomplete.")
}

# Build the four manuscript panels and collect one shared sex legend.
study_count_breaks <- function(limits) {
  breaks <- unique(round(scales::breaks_pretty(n = 5)(limits)))
  breaks[breaks >= 0]
}

panel_theme <- theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.y = element_blank(),
    plot.title = element_text(face = "bold", size = 12)
  )

sex_colours <- c(
  Female = "#D8806E",
  Male = "#7691A1",
  Mixed = "#3E5571",
  NI = "#999999"
)
present_sexes <- sex_legend_order[
  sex_legend_order %in% context_memberships$participant_sex
]

panel_a <- ggplot(design_plot_data, aes(x = studies, y = study_design)) +
  geom_col(width = 0.7, fill = "#74AF8D") +
  geom_text(aes(label = studies), hjust = -0.25, size = 3.5) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.12))) +
  scale_y_discrete(labels = function(x) if_else(x == "NI", "Not established", x)) +
  labs(title = "Study designs", x = "Number of studies") +
  panel_theme

panel_b <- ggplot(method_counts, aes(x = studies, y = measurement_method)) +
  geom_col(width = 0.7, fill = "#74AF8D") +
  geom_text(aes(label = studies), hjust = -0.25, size = 3.5) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Pain measurement methods", x = "Number of studies") +
  panel_theme
if (nrow(method_counts) == 0L) {
  panel_b <- ggplot() +
    annotate("text", x = 0, y = 0, label = "No identified pain measurement methods") +
    labs(title = "Pain measurement methods") +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 12))
}

panel_c <- ggplot(
  induced_counts,
  aes(x = studies, y = pain_context, fill = participant_sex)
) +
  geom_col(width = 0.7, show.legend = TRUE) +
  scale_fill_manual(
    values = sex_colours,
    limits = present_sexes,
    breaks = present_sexes,
    labels = function(x) if_else(x == "NI", "Not established", x),
    drop = FALSE,
    name = "Participant sex"
  ) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Experimentally induced pain", x = "Number of studies") +
  guides(fill = if (nrow(clinical_counts) == 0L) "legend" else "none") +
  panel_theme
if (nrow(induced_counts) == 0L) {
  panel_c <- ggplot() +
    annotate("text", x = 0, y = 0, label = "No identified induced pain contexts") +
    labs(title = "Experimentally induced pain") +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 12))
}

panel_d <- ggplot(
  clinical_counts,
  aes(x = studies, y = pain_context, fill = participant_sex)
) +
  geom_col(width = 0.7, show.legend = TRUE) +
  scale_fill_manual(
    values = sex_colours,
    limits = present_sexes,
    breaks = present_sexes,
    labels = function(x) if_else(x == "NI", "Not established", x),
    drop = FALSE,
    name = "Participant sex"
  ) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Clinical pain", subtitle = "Includes procedural pain and pain prevention",
       x = "Number of studies") +
  panel_theme
if (nrow(clinical_counts) == 0L) {
  panel_d <- ggplot() +
    annotate("text", x = 0, y = 0, label = "No identified clinical pain contexts") +
    labs(title = "Clinical pain", subtitle = "Includes procedural pain and pain prevention") +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 12))
}

figure_2 <- wrap_plots(
  panel_a, panel_b, panel_c, panel_d,
  ncol = 2,
  guides = "collect"
) +
  plot_annotation(tag_levels = "a", tag_suffix = ".") &
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold")
  )

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(in_text_results, file.path(output_dir, "in_text_results.csv"))
ggsave(
  filename = file.path(output_dir, "figure_2_study_designs.png"),
  plot = figure_2,
  device = ragg::agg_png,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white"
)
# Export scalable text and lines with embedded fonts for publication.
ggsave(
  filename = file.path(output_dir, "figure_2_study_designs.pdf"),
  plot = figure_2,
  device = grDevices::cairo_pdf,
  width = 12,
  height = 10,
  units = "in",
  fallback_resolution = 600,
  bg = "white"
)

message("Section 02 outputs written to: ", output_dir)
