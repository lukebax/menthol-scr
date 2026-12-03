# Topical menthol scoping review

Extracted study data and reproducible R analyses for a scoping review of topical menthol as an analgesic. The analyses describe study designs, populations, interventions, comparators, efficacy reporting, and adverse-event reporting. They do not estimate a pooled treatment effect or establish efficacy or safety.

## Repository layout

- `analysis/`: six numbered R scripts, one for each Results subsection.
- `data/data_extraction_form.csv`: study-level extracted data.
- `data/data_dictionary.csv`: definitions, extraction rules, and permitted values for every data column.
- `data/extraction_instructions.md`: the extraction procedure and source-checking instructions.
- `data/who_country_regions.csv`: the dated country-to-WHO-region reference used during extraction.
- `menthol-scr.Rproj`: the RStudio project.
- `LICENSE`: MIT licence.

`NI` means applicable information was not identified; `N/A` means the field does not apply under its dictionary rule.

## Extracting study data

The complete extraction package is the four files in [`data/`](data/). Start with [extraction_instructions.md](data/extraction_instructions.md), then use the [dictionary](data/data_dictionary.csv) to complete the [form](data/data_extraction_form.csv). The instructions include guidance for opening and saving the CSV files in a spreadsheet application. The package can be used independently with the relevant articles and supporting sources; running the R scripts is not required for extraction.

Use one row per included study. First check whether a report describes a study already in the form. Link a companion report to the existing study and reconcile any new information in that row. For a new study, assign the next unused `R001`-style identifier and complete all fields from the original article, its formal supplements, and the supporting sources specified in the instructions. Keep existing study identifiers stable. Record the EPPI-Reviewer identifier when supplied, or `N/A` if no such record exists. Retain the supporting source locations in one evidence note per study.

For baseline age, check each whole-study limit independently. If an age is documented for a smaller group or an individual, retain it with the population it describes. The [age instructions](data/extraction_instructions.md#participant-age-at-baseline) give examples for ranges, single endpoints, and individual ages.

For an independent re-extraction, begin with a blank proposed row and the study identifiers, check it against the sources, and reconcile it with the existing row before replacing any data. Preserve the evidence for any correction. An unfinished blank is not equivalent to `NI`, `N/A`, or zero. Run the analyses only when all included rows are complete.

The dictionary defines the permitted categories. If a new study requires an additional category, resolve its definition and update the dictionary and affected analysis checks, labels, ordering, and colours together before including it in the results. The [country-region lookup](data/who_country_regions.csv) preserves the classification dated in the extraction instructions; do not silently replace it with a later classification.

## Running the analyses

1. Clone this repository or download and extract its ZIP file anywhere on your computer.
2. Open `menthol-scr.Rproj` in RStudio. This sets the project folder as the working directory; no file paths need editing.
3. If needed, install the required R packages once in the RStudio Console:

   ```r
   install.packages(c(
     "readr", "dplyr", "tidyr", "stringr", "ggplot2", "patchwork",
     "ggrain", "sf", "countrycode", "rnaturalearth", "rnaturalearthdata",
     "flextable", "officer", "ragg", "scales", "ggpp", "gtable"
   ), repos = "https://cloud.r-project.org")
   ```

4. Open each script in `analysis/`, in order from `01` to `06`, and click **Source** to run the whole script. Each script reads the data directly and can also run independently.

Tested with R 4.6.2 and RStudio 2026.11.1+204 on macOS. PDF export requires an R build with Cairo support. The project contains all the data needed to run the scripts. Tables use Arial, so appearance may vary if that font is unavailable.

## Outputs

The scripts create `outputs/` automatically, with one subfolder per subsection:

| Script | Main output |
| --- | --- |
| 01 | Table 1: study characteristics, as CSV and Word files |
| 02 | Figure 2: study designs and pain measurements/contexts |
| 03 | Figure 3: study populations |
| 04 | Figure 4: interventions, co-interventions, and comparators |
| 05 | Figure 5: eligible efficacy findings per study, numerical reporting, and registration |
| 06 | Table 2: adverse-event reporting, as CSV and Word files |

Each script also writes an `in_text_results.csv` containing named summary values. Together, the scripts produce four PNG figures, four PDF figures, two CSV/Word table pairs, and six summary CSVs: 18 files. Re-running a script replaces its generated files.

For a fresh run, open a project copy with an empty or absent `outputs/` folder. Check that each requested script finishes and its complete set of files opens before using the results. Keep the previous verified outputs until their replacements have been checked.

Section 01 gives the number of included studies, the numbers with known and missing sample sizes, and the sum of the known sizes. The stable result `participants_in_studies_with_known_sizes` replaces the earlier key that embedded the study counts in its name. It returns `NI` if all exact sizes are unknown.

St. Cyr enrolled 32 participants and confirmed gel use in 25 completers. Treillet screened 22 patients and confirmed treatment in the 21 analysed. These reports establish at least 46 additional treatment starts (25 + 21). The exact number who started treatment in each study remains unknown, so both sample-size entries are coded `NI`. [St. Cyr et al.](https://doi.org/10.3389/fneur.2015.00011) · [Treillet et al.](https://doi.org/10.1080/15360288.2026.2709501)

For age, Section 01 reports coverage of the whole study population, the youngest and oldest documented ages, and the contributing study IDs. It uses each available numeric endpoint and the defined opening statements for observed ages in `age_summary`. The accompanying population descriptions distinguish a whole-study endpoint from an age observed in a subset. Means, quartiles, and eligibility limits cannot establish an observed extreme.

Table 1 distinguishes clinical pain, including pain assessed in prevention studies, from experimentally induced pain. Where a study assessed both, the script identifies each description using a source-checked assignment. Check any new mixed-context study against the article and add its assignments in Section 01. Separate lines preserve distinct regimens and co-interventions. A shared dose and frequency appears once only when all listed regimens explicitly give the same complete instruction.

In Sections 02 and 03, in-text results for clinical pain use `clinical` in their names in place of `pre_existing`. Counts of study designs and sex composition include permitted categories with zero studies. Each included study contributes once to each of these two distributions. A study can contribute to both the clinical and the experimentally induced pain panels. Figure 3d gives the number of studies with a known sample size.

The PDFs use Cairo to provide scalable vector text and lines with embedded fonts. They are saved alongside the PNGs in the same output folders and at the same physical figure sizes. Any bitmap fallback uses 600 dpi.

Countries not separately represented in the coarse world map are listed with their study counts beneath Figure 3 and remain included in the country and regional summaries.

Each point in Figure 4b is a distinct reported menthol percentage within a study, retaining its basis and qualification. One preparation can contribute both a nominal strength and a measured concentration. Values used for both therapeutic investigation and masking count once overall and once under each purpose. Ranges and product percentages with unknown menthol content are excluded from the plot. A study with a usable value for one preparation can still have unresolved information for another. Comparator roles follow the study design. A nominal placebo or masking label does not establish pharmacological inactivity.

The three Section 04 summaries of unresolved menthol concentration count studies with at least one concentration entry explicitly coded `NI`. Ten studies met this definition. Two also had a usable menthol concentration, and eight did not. Two further studies reported peppermint-oil percentages with unknown menthol content but had no `NI` entry.

Figure 5a gives the confirmed minimum number of eligible efficacy findings per study across the pain contexts it assessed. These can include distinct comparisons or pain findings from descriptive case reports. For numerical reporting, Section 05 gives the number of non-case studies with at least one counted comparison, how many had at least one confirmed estimate, and how many had an unresolved estimate count. Matching precision is assessed for the same comparisons. Descriptive case reports have no comparative estimate denominator.

Table 2 includes studies that reported events, explicitly reported none, or provided limited or unclear information. The in-text summary also counts studies with no identified adverse-event information. Each study contributes to one reporting category. The table preserves the reported scope and any uncertainty about whether an event was attributable to menthol.

The `outputs/` folder is intentionally excluded from Git. Generated results are reproduced locally from the supplied data and scripts.

## Licence

This repository is available under the [MIT licence](LICENSE).
