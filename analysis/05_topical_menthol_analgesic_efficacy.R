# Open menthol-scr.Rproj, then run this whole script.
# It counts reported efficacy findings and describes the availability of numerical
# estimates and matching precision for counted comparisons, and study registration.
# Figure 5 and the in-text quantities are saved in the Section 05 output folder.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(patchwork)
  library(ggrain)
})

# Category lists have labelled lines in the dictionary; explanatory prose is not parsed.
dictionary <- read_csv(
  file.path("data", "data_dictionary.csv"),
  col_types = cols(.default = col_character()),
  name_repair = "check_unique", na = character(), show_col_types = FALSE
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

output_dir <- file.path("outputs", "05_topical_menthol_analgesic_efficacy")
count_fields <- c(
  "efficacy_result_count", "efficacy_effect_estimate_count",
  "efficacy_effect_estimate_with_precision_count"
)
required_columns <- c(
  "record_id", "eppi_record_id", "first_author", "publication_year", "study_design",
  count_fields, "study_registration"
)
studies <- read_csv(
  file.path("data", "data_extraction_form.csv"),
  col_types = cols(.default = col_character()),
  name_repair = "check_unique", na = character(), show_col_types = FALSE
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
if (!all(required_columns %in% names(studies))) {
  stop("The extraction form is missing a column needed for Section 05.")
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

# A real EPPI-Reviewer record can identify only one included study.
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
studies <- studies |> select(all_of(required_columns))

# In cross-field checks, only established contradictions are errors. The
# dictionary specifies separately which counts can legitimately be unknown.
check_rows <- function(invalid, problem) {
  ids <- studies$record_id[which(invalid)]
  if (length(ids)) stop(problem, " Record IDs: ", paste(ids, collapse = ", "), ".")
}
check_rows(!grepl("^[0-9]{4}$", studies$publication_year) |
             studies$first_author %in% c("NI", "N/A"),
           "Check first_author and publication_year.")
check_rows(!grepl("^R([0-9]{3}|[1-9][0-9]{3,})$", studies$record_id) |
             studies$record_id == "R000",
           "record_id must use R001-style study identifiers.")
for (field in count_fields) {
  allowed <- if (field == "efficacy_result_count") "^([0-9]+|NI)$" else "^([0-9]+|NI|N/A)$"
  check_rows(!grepl(allowed, studies[[field]]), paste("Invalid count in", field))
}
check_rows(!studies$study_design %in% dictionary_values("study_design"),
           "Unrecognised study_design.")
case_report <- studies$study_design == "Case report"
check_rows((studies$efficacy_effect_estimate_count == "N/A") != case_report |
             (studies$efficacy_effect_estimate_with_precision_count == "N/A") != case_report,
           "Only descriptive case reports use N/A, in both estimate and precision counts.")
allowed_registration <- dictionary_values("study_registration")
registration_levels <- c(
  "Prospective", "Retrospective",
  "No sufficiently matched public registry record located", "Unresolved"
)
if (!setequal(allowed_registration, c(registration_levels[1:3], "NI"))) {
  stop("The registration categories have changed; update the Section 05 summaries and legend.")
}
check_rows(!studies$study_registration %in% allowed_registration, "Unrecognised study_registration.")

studies <- studies |>
  mutate(
    across(all_of(count_fields), ~ as.double(na_if(na_if(.x, "NI"), "N/A"))),
    study_registration = if_else(study_registration == "NI", "Unresolved", study_registration),
    study_label = paste0(first_author, " (", publication_year, ") [", record_id, "]")
  )
for (field in count_fields) {
  check_rows(is.infinite(studies[[field]]), paste("Non-finite count in", field))
}
with(studies, {
  check_rows(efficacy_effect_estimate_count > efficacy_result_count |
               efficacy_effect_estimate_with_precision_count > efficacy_effect_estimate_count |
               efficacy_effect_estimate_with_precision_count > efficacy_result_count,
             "Precision cannot exceed available estimates or estimates exceed counted findings.")
  check_rows(!case_report & efficacy_result_count == 0 &
               (is.na(efficacy_effect_estimate_count) | efficacy_effect_estimate_count != 0 |
                  is.na(efficacy_effect_estimate_with_precision_count) |
                  efficacy_effect_estimate_with_precision_count != 0),
             "Zero eligible comparisons require zero estimate and precision counts.")
  check_rows(!case_report & efficacy_effect_estimate_count == 0 &
               (is.na(efficacy_effect_estimate_with_precision_count) |
                  efficacy_effect_estimate_with_precision_count != 0),
             "Zero estimates require zero estimates with precision.")
  check_rows(is.na(efficacy_result_count) &
               (efficacy_effect_estimate_count > 0 | efficacy_effect_estimate_with_precision_count > 0),
             "A confirmed estimate or matching precision requires a known positive comparison count.")
  check_rows(is.na(efficacy_effect_estimate_count) & efficacy_effect_estimate_with_precision_count > 0,
             "Confirmed matching precision requires a known positive estimate count.")
})
result_counts <- studies$efficacy_result_count[!is.na(studies$efficacy_result_count)]

# Only studies with a confirmed eligible comparison enter the abstract's
# denominator for estimates. A case report can contribute descriptive findings.
studies_with_comparisons <- studies |> filter(study_design != "Case report", efficacy_result_count > 0)

# Each numerical-reporting category counts studies. Case reports, studies
# with zero comparisons, and unresolved counts retain distinct categories.
coverage_levels <- c("All", "Some", "None", "No counted comparisons", "N/A", "Unresolved")
coverage_counts <- studies |>
  select(record_id, study_design, all_of(count_fields)) |>
  pivot_longer(all_of(count_fields[2:3]), names_to = "reporting_field", values_to = "available") |>
  mutate(
    reporting_field = factor(reporting_field, levels = count_fields[2:3]),
    coverage = case_when(
      study_design == "Case report" ~ "N/A",
      efficacy_result_count == 0 ~ "No counted comparisons",
      is.na(efficacy_result_count) | is.na(available) ~ "Unresolved",
      available == efficacy_result_count ~ "All",
      available == 0 ~ "None",
      TRUE ~ "Some"
    ),
    coverage = factor(coverage, levels = coverage_levels)
  ) |>
  count(reporting_field, coverage, name = "studies", .drop = FALSE)

registration_counts <- studies |>
  mutate(study_registration = factor(study_registration, levels = registration_levels)) |>
  count(study_registration, name = "studies", .drop = FALSE)
registration_labels <- studies |>
  filter(study_registration %in% c("Prospective", "Retrospective")) |>
  mutate(study_registration = factor(study_registration, levels = c("Prospective", "Retrospective"))) |>
  arrange(first_author, publication_year, record_id, .locale = "en") |>
  group_by(study_registration, .drop = FALSE) |>
  summarise(labels = if (n() == 0L) "None" else paste(study_label, collapse = "; "), .groups = "drop")

# These summaries count confirmed availability. Where a study has at least one
# comparison but its estimate count is unknown, disclose that uncertainty.
efficacy_results <- c(
  included_studies = nrow(studies),
  studies_with_unresolved_efficacy_result_count = sum(is.na(studies$efficacy_result_count)),
  studies_with_multiple_efficacy_results = sum(result_counts > 1),
  median_efficacy_results_per_study = if (length(result_counts)) median(result_counts) else "NI",
  efficacy_results_per_study_iqr = if (length(result_counts)) {
    paste(quantile(result_counts, c(0.25, 0.75), names = FALSE), collapse = "–")
  } else "NI",
  efficacy_results_per_study_range = if (length(result_counts)) {
    paste(range(result_counts), collapse = "–")
  } else "NI",
  studies_with_at_least_one_counted_comparison = nrow(studies_with_comparisons),
  studies_with_at_least_one_confirmed_effect_estimate =
    sum(studies_with_comparisons$efficacy_effect_estimate_count > 0, na.rm = TRUE),
  studies_with_counted_comparisons_and_unresolved_estimate_count =
    sum(is.na(studies_with_comparisons$efficacy_effect_estimate_count))
)
in_text_results <- bind_rows(
  tibble(result = names(efficacy_results), value = as.character(efficacy_results)),
  coverage_counts |>
    transmute(
      result = paste0(
        if_else(reporting_field == count_fields[2], "effect_estimate", "precision"),
        "_coverage_",
        if_else(coverage == "N/A", "not_applicable",
                gsub(" ", "_", tolower(as.character(coverage)))),
        "_studies"
      ),
      value = as.character(studies)
    ),
  tibble(
    result = c(
      "prospectively_registered_studies", "retrospectively_registered_studies",
      "studies_with_no_sufficiently_matched_public_registry_record",
      "studies_with_unresolved_registration", "prospectively_registered_study_labels",
      "retrospectively_registered_study_labels"
    ),
    value = c(as.character(registration_counts$studies), registration_labels$labels)
  )
)

# Keep count ticks whole; B uses coverage order and C uses frequency.
study_count_breaks <- function(limits) {
  breaks <- unique(round(scales::breaks_pretty(n = 5)(limits)))
  breaks[breaks >= 0]
}
coverage_colours <- c(
  All = "#74AF8D", Some = "#EEC979", None = "#D8806E",
  `No counted comparisons` = "#8BA3AA", `N/A` = "#3E5571", Unresolved = "#B7B7B7"
)
figure_theme <- theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 12),
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(8, 12, 8, 8)
  )
rain_colour <- "#74AF8D"
result_plot_data <- studies |>
  filter(!is.na(efficacy_result_count)) |>
  arrange(record_id)
result_count_breaks <- study_count_breaks(c(0, max(c(1, result_counts))))
result_count_upper_limit <- max(c(1, result_counts, result_count_breaks))
rain_point_position <- ggpp::position_jitternudge(
  width = 0.065, height = 0, seed = 1, x = -0.4,
  nudge.from = "jittered", kept.origin = "none"
)

# One point per study, including zero counts and descriptive case reports.
# Omit the density when there is no variation; retain its points and boxplot.
panel_a <- ggplot(result_plot_data, aes(x = factor(""), y = efficacy_result_count)) +
  {if (n_distinct(result_counts) > 1L) geom_rain(
    seed = 1,
    rain.side = "r",
    point.args = list(colour = rain_colour, size = 2.5, alpha = 0.5),
    point.args.pos = list(position = rain_point_position),
    boxplot.args = list(
      fill = scales::alpha(rain_colour, 0.5),
      colour = rain_colour,
      linewidth = 1,
      outlier.shape = NA
    ),
    boxplot.args.pos = list(width = 0.1, position = position_nudge(x = -0.15)),
    violin.args = list(
      fill = rain_colour,
      colour = rain_colour,
      linewidth = 1,
      alpha = 0.5,
      adjust = 1,
      trim = TRUE
    ),
    violin.args.pos = list(
      side = "r", width = 0.7, quantiles = NULL,
      position = position_nudge(x = 0)
    )
  ) else list(
    geom_boxplot(
      fill = scales::alpha(rain_colour, 0.5), colour = rain_colour,
      linewidth = 1, outlier.shape = NA, width = 0.1,
      position = position_nudge(x = -0.15)
    ),
    geom_point(
      colour = rain_colour, size = 2.5, alpha = 0.5,
      position = rain_point_position
    )
  )} +
  scale_x_discrete(expand = expansion(add = c(0.55, 0.35))) +
  scale_y_continuous(
    limits = c(0, result_count_upper_limit),
    breaks = result_count_breaks,
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  labs(
    title = "Efficacy findings", subtitle = "Confirmed minimum across\nassessed pain contexts",
    x = NULL, y = "Eligible findings per study"
  ) +
  theme_classic(base_size = 11) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.line.x = element_blank(),
    plot.title = element_text(face = "bold", size = 12),
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(8, 12, 8, 8)
  )
if (length(result_counts) == 0L) {
  panel_a <- ggplot() +
    annotate("text", x = 0, y = 0, label = "No established counts\nof eligible findings") +
    labs(title = "Efficacy findings") +
    theme_void(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      plot.tag = element_text(face = "bold"),
      plot.margin = margin(8, 12, 8, 8)
    )
}

coverage_plot_data <- coverage_counts |>
  filter(coverage != "Unresolved" | any(studies[coverage == "Unresolved"] > 0)) |>
  filter(coverage != "No counted comparisons" | any(studies[coverage == "No counted comparisons"] > 0)) |>
  mutate(
    coverage = factor(coverage, levels = rev(coverage_levels)),
    reporting = factor(
      reporting_field, levels = count_fields[2:3],
      labels = c("Effect estimate", "Effect estimate with precision")
    )
  )
panel_b <- ggplot(coverage_plot_data, aes(studies, coverage, fill = coverage, alpha = reporting)) +
  geom_col(position = position_dodge(width = 0.8, reverse = TRUE), width = 0.65, orientation = "y") +
  geom_text(
    aes(label = studies, group = reporting), position = position_dodge(width = 0.8, reverse = TRUE),
    hjust = -0.3, size = 3.5, alpha = 1
  ) +
  scale_fill_manual(values = coverage_colours, guide = "none") +
  scale_alpha_manual(values = c(1, 0.5)) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.2))) +
  scale_y_discrete(labels = function(x) ifelse(
    x == "No counted comparisons", "No counted\ncomparisons", x
  )) +
  labs(title = "Numerical reporting", x = "Number of studies", y = NULL, alpha = NULL) +
  figure_theme +
  theme(panel.grid.major.y = element_blank(), legend.position = "bottom") +
  guides(alpha = guide_legend(nrow = 1, override.aes = list(fill = "#555555")))

registration_plot_data <- registration_counts |>
  filter(study_registration != "Unresolved" | studies > 0) |>
  mutate(study_registration = as.character(study_registration)) |>
  arrange(desc(studies), study_registration, .locale = "en") |>
  mutate(study_registration = factor(study_registration, levels = rev(study_registration)))
panel_c <- ggplot(registration_plot_data, aes(studies, study_registration, fill = study_registration)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = studies), hjust = -0.3, size = 3.5) +
  scale_fill_manual(values = setNames(
    unname(coverage_colours[c("All", "Some", "None", "Unresolved")]), registration_levels
  ), guide = "none") +
  scale_y_discrete(labels = c(
    Prospective = "Prospective", Retrospective = "Retrospective",
    `No sufficiently matched public registry record located` = "No sufficiently\nmatched public\nregistry record\nlocated",
    Unresolved = "Unresolved"
  )) +
  scale_x_continuous(breaks = study_count_breaks, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Study registration", x = "Number of studies", y = NULL) +
  figure_theme + theme(panel.grid.major.y = element_blank())

# Place the distribution, reporting coverage, and registration side by side.
figure_5 <- (panel_a | panel_b | panel_c) +
  plot_layout(widths = c(0.8, 1.1, 1.1), guides = "collect") +
  plot_annotation(tag_levels = "a", tag_suffix = ".") &
  theme(legend.position = "bottom", legend.direction = "horizontal")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(in_text_results, file.path(output_dir, "in_text_results.csv"))
ggsave(
  file.path(output_dir, "figure_5_topical_menthol_analgesic_efficacy.png"), figure_5,
  device = ragg::agg_png, width = 10, height = 4.2, units = "in", dpi = 300,
  bg = "white"
)
# Export scalable text and lines with embedded fonts for publication.
ggsave(
  file.path(output_dir, "figure_5_topical_menthol_analgesic_efficacy.pdf"), figure_5,
  device = grDevices::cairo_pdf, width = 10, height = 4.2, units = "in",
  fallback_resolution = 600, bg = "white"
)

message("Section 05 outputs written to: ", output_dir)
