################################################################################
# 16_brand_level_benchmark.R
# Benchmarks the item-level bounds against the brand-level prescription counts
# the Department publishes in the annual PBS Expenditure and Prescriptions
# Report
#
# The report's Table 5(g) lists every PBS biosimilar brand and Table 5(e) the
# top 50 brands, with brand taken from the manufacturer code in PBS Online
# Claims data (records with a missing code are excluded). Tables 5(a)/5(d) give
# the molecule total. Counts are subsidised (above co-payment) prescriptions,
# Section 85 and Section 100, excluding Efficient Funding of Chemotherapy, by
# financial year.
#
# Brand-level share for a molecule:
#   - reference brand in the top 50 (adalimumab: Humira): lower = biosimilar /
#     molecule total, upper = 1 - reference / molecule total (the gap is
#     prescriptions with a missing manufacturer code)
#   - reference brand not reported (etanercept, infliximab): lower = biosimilar /
#     molecule total only
#
# Requires pdftotext (poppler) on the PATH.
#
# Inputs:
#   - data/raw/pbs_expenditure_prescriptions/PBS-Expenditure-prescriptions-report-2022-23.pdf
#   - data/raw/pbs_expenditure_prescriptions/PBS-Expenditure-prescriptions-report-2023-24.pdf
#   - data/raw/pbs_expenditure_prescriptions/Expenditure-prescriptions-report-tables-2024-25.pdf
#   - outputs/tables/tbl_item_class_monthly.csv        (script 11)
#   - data/processed/market_share_national.csv          (conventional series)
#   - outputs/tables/tbl_item_class_monthly_archived.csv (script 13)
# Outputs:
#   - outputs/tables/tbl_brand_level_counts.csv
#   - outputs/tables/table3_brand_level_benchmark.csv
#   - outputs/tables/tbl_rituximab_iqvia_window.csv
#   - outputs/tables/tbl_infliximab_sc_sensitivity.csv
#   - outputs/tables/tbl_etanercept_persistence_window.csv
################################################################################

library(tidyverse)
library(here)
library(cli)

# Brand tables first appear in the 2022-23 report; earlier reports (checked back
# to 2015-16) tabulate molecules only.
reports <- tribble(
  ~fy,       ~file,
  "2022-23", "PBS-Expenditure-prescriptions-report-2022-23.pdf",
  "2023-24", "PBS-Expenditure-prescriptions-report-2023-24.pdf",
  "2024-25", "Expenditure-prescriptions-report-tables-2024-25.pdf"
)

molecules <- c("ADALIMUMAB", "ETANERCEPT", "INFLIXIMAB")
reference_brands <- c(ADALIMUMAB = "Humira", ETANERCEPT = "Enbrel", INFLIXIMAB = "Remicade")

num <- function(x) as.numeric(gsub(",", "", x))

read_report <- function(fy, file) {
  txt <- tempfile(fileext = ".txt")
  status <- system2("pdftotext", c("-layout", shQuote(here("data", "raw", "pbs_expenditure_prescriptions", file)),
                                   shQuote(txt)))
  stopifnot(status == 0)
  lines <- readLines(txt, warn = FALSE)

  # Brand rows: "[rank]  Brand®  DRUG  prescriptions  $cost ..."
  brand_re <- "^\\s*(?:\\d+\\s+)?([A-Z][A-Za-z ]*?)®\\s+([A-Z][A-Z ]+?)\\s{2,}([\\d,]+)\\s+\\$"
  brands <- str_match(lines, brand_re) %>% as_tibble(.name_repair = "minimal") %>%
    set_names(c("line", "brand", "drug", "prescriptions")) %>%
    filter(!is.na(line), drug %in% molecules) %>%
    distinct(brand, drug, .keep_all = TRUE) %>%
    transmute(fy, drug, brand, prescriptions = num(prescriptions),
              is_reference = brand == reference_brands[drug])

  # Molecule rows: "rank  DRUG  prescriptions  $cost ..." (same total in each table)
  drug_re <- paste0("^\\s*\\d+\\s+(", paste(molecules, collapse = "|"), ")\\s{2,}([\\d,]+)\\s+\\$")
  totals <- str_match(lines, drug_re) %>% as_tibble(.name_repair = "minimal") %>%
    set_names(c("line", "drug", "prescriptions")) %>%
    filter(!is.na(line)) %>%
    distinct(drug, .keep_all = TRUE) %>%
    transmute(fy, drug, molecule_total = num(prescriptions))

  brands %>% left_join(totals, by = c("fy", "drug"))
}

counts <- pmap_dfr(reports, read_report)
write_csv(counts, here("outputs", "tables", "tbl_brand_level_counts.csv"))
print(counts, n = Inf)

brand_share <- counts %>%
  group_by(fy, molecule = tolower(drug)) %>%
  summarise(
    molecule_total = first(molecule_total),
    biosimilar_rx = sum(prescriptions[!is_reference]),
    reference_rx = if (any(is_reference)) sum(prescriptions[is_reference]) else NA_real_,
    n_biosimilar_brands = sum(!is_reference),
    .groups = "drop"
  ) %>%
  identity()

# ─── Item-level bounds and conventional share over the same financial years ─

fy_of <- function(d) if_else(month(d) >= 7,
                              paste0(year(d), "-", substr(year(d) + 1, 3, 4)),
                              paste0(year(d) - 1, "-", substr(year(d), 3, 4)))

item_fy <- read_csv(here("outputs", "tables", "tbl_item_class_monthly.csv"),
                    show_col_types = FALSE, guess_max = Inf) %>%
  filter(molecule %in% tolower(molecules)) %>%
  mutate(fy = fy_of(period)) %>%
  filter(fy %in% reports$fy) %>%
  group_by(molecule, fy) %>%
  summarise(months = n(), item_total_rx = sum(total_rx),
            item_lower = sum(biosimilar_only) / sum(total_rx),
            item_upper = 1 - sum(reference_only) / sum(total_rx),
            .groups = "drop")

# Bounds from the archived item listings over the same financial years. These
# use each item's composition at the time; the February 2026 Schedule bounds
# above assume the current composition held throughout.
archived_fy <- read_csv(here("outputs", "tables", "tbl_item_class_monthly_archived.csv"),
                        show_col_types = FALSE) %>%
  filter(molecule %in% tolower(molecules)) %>%
  mutate(fy = fy_of(period)) %>%
  filter(fy %in% reports$fy) %>%
  group_by(molecule, fy) %>%
  summarise(archived_lower = sum(biosimilar_only) / sum(total_rx),
            archived_upper = 1 - sum(reference_only) / sum(total_rx),
            archived_classified = sum(biosimilar_only + mixed + reference_only) / sum(total_rx),
            .groups = "drop")

conventional_fy <- read_csv(here("data", "processed", "market_share_national.csv"),
                            show_col_types = FALSE) %>%
  filter(molecule %in% tolower(molecules)) %>%
  mutate(fy = fy_of(period)) %>%
  filter(fy %in% reports$fy) %>%
  group_by(molecule, fy) %>%
  summarise(conventional = sum(biosimilar_rx) / sum(total_rx), .groups = "drop")

# Where the report does not tabulate the molecule total (infliximab 2024-25,
# outside the top 50 by cost), the item-statistics total for the same months is
# the denominator. It includes under co-payment prescriptions, so it is slightly
# larger than a report total would be and the share is slightly conservative.
benchmark <- brand_share %>%
  left_join(item_fy, by = c("molecule", "fy")) %>%
  left_join(archived_fy, by = c("molecule", "fy")) %>%
  left_join(conventional_fy, by = c("molecule", "fy")) %>%
  mutate(
    denominator = if_else(is.na(molecule_total), "item statistics", "report"),
    denom_rx = coalesce(molecule_total, item_total_rx),
    brand_lower = biosimilar_rx / denom_rx,
    brand_upper = if_else(is.na(reference_rx), NA_real_, 1 - reference_rx / denom_rx),
    item_vs_report_total_pct = 100 * (item_total_rx / molecule_total - 1),
    missing_code_pct = 100 * (denom_rx - biosimilar_rx - reference_rx) / denom_rx) %>%
  mutate(
    # True share lies in [brand_lower, brand_upper] (upper = 1 where the
    # reference brand is not tabulated) and in the item-level bounds. The two
    # sources are consistent when those intervals overlap; where the brand
    # interval is one-sided the check is weak.
    brand_two_sided = !is.na(brand_upper),
    consistent_with_snapshot_bounds = brand_lower <= item_upper + 1e-9 &
      coalesce(brand_upper, 1) >= item_lower - 1e-9,
    consistent_with_archived_bounds = brand_lower <= archived_upper + 1e-9 &
      coalesce(brand_upper, 1) >= archived_lower - 1e-9,
    brand_range_inside_snapshot_bounds = brand_lower >= item_lower - 1e-9 &
      coalesce(brand_upper, brand_lower) <= item_upper + 1e-9,
    brand_range_inside_archived_bounds = brand_lower >= archived_lower - 1e-9 &
      coalesce(brand_upper, brand_lower) <= archived_upper + 1e-9,
    conventional_minus_brand_pp = 100 * (conventional - brand_lower)
  ) %>%
  arrange(molecule, fy)

write_csv(benchmark, here("outputs", "tables", "table3_brand_level_benchmark.csv"))
benchmark %>%
  mutate(across(c(brand_lower, brand_upper, item_lower, item_upper, archived_lower, archived_upper, conventional), ~ round(100 * .x, 1)),
         conventional_minus_brand_pp = round(conventional_minus_brand_pp, 1)) %>%
  select(molecule, fy, denominator, molecule_total, item_total_rx, brand_lower, brand_upper,
         item_lower, item_upper, archived_lower, archived_upper, conventional,
         conventional_minus_brand_pp, consistent_with_snapshot_bounds,
         consistent_with_archived_bounds, brand_range_inside_snapshot_bounds,
         brand_range_inside_archived_bounds) %>%
  print(width = Inf)

# ─── Rituximab: IQVIA sales comparison window ───────────────────────────────
# Hillen et al. (Value Health Reg Issues 2025;50:101173, Table 4) report the
# biosimilar share of rituximab standardised units over the 12 months after
# biosimilar entry, from quarterly IQVIA-MIDAS hospital and retail sales. Entry
# is taken as October 2019 (Riximyo PBS listing; their 1.25 years of
# biosimilar market time to the end of 2020 agrees), so the window is
# October 2019 to September 2020. Bounds are volume-weighted over the window.

iqvia_window <- read_csv(here("outputs", "tables", "tbl_item_class_monthly_archived.csv"),
                         show_col_types = FALSE) %>%
  filter(molecule == "rituximab",
         period >= as.Date("2019-10-01"), period <= as.Date("2020-09-01")) %>%
  summarise(months = n(),
            archived_lower = weighted.mean(archived_lower, total_rx),
            archived_upper = weighted.mean(archived_upper, total_rx),
            conventional = weighted.mean(conventional_share, total_rx),
            total_rx = sum(total_rx))
write_csv(iqvia_window, here("outputs", "tables", "tbl_rituximab_iqvia_window.csv"))
print(iqvia_window)

# ─── Infliximab: sensitivity to the subcutaneous formulation ────────────────
# Remsima SC is a subcutaneous infliximab with no subcutaneous reference
# product and a shorter dosing interval than intravenous infliximab, so its
# prescriptions are not substitutable with Remicade and are not comparable in
# unit. The sensitivity removes it from numerator and denominator, leaving the
# intravenous market.

sc_sens <- counts %>%
  filter(drug == "INFLIXIMAB") %>%
  group_by(fy) %>%
  summarise(biosimilar_rx = sum(prescriptions[!is_reference]),
            remsima_sc_rx = sum(prescriptions[brand == "Remsima SC"]),
            .groups = "drop") %>%
  left_join(benchmark %>% filter(molecule == "infliximab") %>%
              select(fy, denominator, denom_rx, brand_lower), by = "fy") %>%
  mutate(sc_share_of_biosimilar = remsima_sc_rx / biosimilar_rx,
         sc_share_of_molecule = remsima_sc_rx / denom_rx,
         iv_only_brand_lower = (biosimilar_rx - remsima_sc_rx) / (denom_rx - remsima_sc_rx))
write_csv(sc_sens, here("outputs", "tables", "tbl_infliximab_sc_sensitivity.csv"))
print(sc_sens, width = Inf)

# ─── Etanercept: the Yiu et al. 2025 contemporary-cohort window ─────────────
# Yiu et al. (Pharm Med 2025;39(5):369-381) could not distinguish biosimilar
# from originator etanercept in PBS data and assumed that about 40% of a cohort
# initiating 1 April 2018 to 31 March 2022 (followed to 31 March 2023) received
# the biosimilar, from the 2023-24 brand count. This gives what the item
# statistics identify over the initiation and follow-up windows.

etan_tv <- read_csv(here("outputs", "tables", "tbl_item_class_monthly_archived.csv"),
                    show_col_types = FALSE) %>% filter(molecule == "etanercept")
window_bounds <- function(label, from, to) {
  etan_tv %>% filter(period >= as.Date(from), period <= as.Date(to)) %>%
    summarise(window = label, from = as.Date(from), to = as.Date(to), months = n(),
              archived_lower = sum(biosimilar_only) / sum(total_rx),
              archived_upper = 1 - sum(reference_only) / sum(total_rx),
              snapshot_lower = weighted.mean(snapshot_lower, total_rx),
              snapshot_upper = weighted.mean(snapshot_upper, total_rx),
              conventional = weighted.mean(conventional_share, total_rx),
              total_rx = sum(total_rx))
}
persist_window <- bind_rows(
  window_bounds("initiation", "2018-04-01", "2022-03-01"),
  window_bounds("initiation and follow-up", "2018-04-01", "2023-03-01")
)
write_csv(persist_window, here("outputs", "tables", "tbl_etanercept_persistence_window.csv"))
print(persist_window, width = Inf)

cli_alert_success("Wrote tbl_brand_level_counts.csv, table3_brand_level_benchmark.csv, tbl_rituximab_iqvia_window.csv")
