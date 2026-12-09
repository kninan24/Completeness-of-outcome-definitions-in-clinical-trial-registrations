######################################################################################################
# Title: Registration and Reporting Timeliness (v3)
# Purpose: Generates tables of the number and proportion of RCTs with information posted on
#          ClinicalTrials.gov (1) prior to journal publication, (2) within 1 year of journal
#          publication, and (3) within 1 year of the actual primary completion date (PCD)
#
#   Main analysis - month-only actual PCDs (YYYY-MM) set to the 1st of the month
#     Table                           - All included RCTs 
#     Supplement                      - RCTs with an ACTUAL primary completion date posted prior to journal publication 
#   Sensitivity analyses - month-only actual PCDs set to the middle of the month (check that the
#   mid-month rule does not change the findings; it does not - all counts identical)
#     Sensitivity analysis (Table)    - All included RCTs
#     Sensitivity analysis (Supplement) - RCTs with an ACTUAL primary completion date posted prior to journal publication
#
# Date last updated: 12/06/2026
# Changes include:
#   - All analyses use the date each item was first posted on ClinicalTrials.gov, from the version
#     history: first_actual_primary_completion_posted_date, first_outcome_results_posted_date,
#     first_adverse_events_posted_date, first_protocol_posted_date and first_sap_posted_date
#   - "Within 1 year" ends on the 1-year calendar anniversary of the reference date
#     (date %m+% years(1)) instead of +365 days
#   - Month-only actual primary completion dates (YYYY-MM) set to the 1st of the month; sensitivity
#     analyses set them to the middle of the month to check that this does not change the findings
#
######################################################################################################

library(tidyverse)
library(lubridate)
library(flextable)
library(officer)

###############################
# Step 1: Setup - Define paths and filenames
###############################
# Entire file path to the folder that holds Posting_Update_CTG_trial_level_data_v3.csv; replace
# "ENTER_FILE_PATH" with it (use forward slashes, e.g. "C:/Users/yourname/Documents/Clean code").
# Outputs are saved in the same folder.
filepath    <- "ENTER_FILE_PATH"
data_file   <- file.path(filepath, "Posting_Update_CTG_trial_level_data_v3.csv")
output_file <- file.path(filepath, "Number_and_proportion_posted_CTG_v3.docx")

# Column holding the actual STUDY START DATE value (footnote only)
study_start_date_col <- "trial_start_date_clean_01"

# Date of the ClinicalTrials.gov pull behind the data file, e.g. as.Date("2026-07-01").
# Used only to flag trials whose 1-year window had not closed by the pull. Leave as NA to skip.
data_pull_date <- as.Date("2026-11-22")   # version histories downloaded 22 November 2026

###############################
# Step 2: Load data and check columns
###############################
df_raw <- read_csv(data_file, show_col_types = FALSE)

required_cols <- c("nct_id", "is_act", "Publication_Date_Prio_Elec",
                   "first_protocol_posted_date", "first_sap_posted_date",
                   "first_adverse_events_posted_date",
                   "first_outcome_results_posted_date",
                   "first_actual_primary_completion_posted_date",
                   "actual_primary_completion_date")

missing_required <- setdiff(required_cols, names(df_raw))
if (length(missing_required) > 0) {
  stop("Required column(s) not found in data file: ",
       paste(missing_required, collapse = ", "))
}

# Columns used for the footnote calculations
optional_cols <- c("funder_sponsor", "disp_first_submit_date", study_start_date_col,
                   "start_date_type_update", "n_versions_listed")

missing_optional <- setdiff(optional_cols, names(df_raw))
if (length(missing_optional) > 0) {
  message("Optional column(s) not found; related footnotes will be skipped: ",
          paste(missing_optional, collapse = ", "))
}

if (any(duplicated(df_raw$nct_id))) {
  stop("Data file has more than one row for some nct_id values; expected one row per trial.")
}

###############################
# Step 3: Helper functions
###############################

# Parse date columns (YYYY-MM-DD or MM/DD/YYYY), replacing placeholder date 3011-01-01 with NA.
# Warns if any non-blank value cannot be parsed.
placeholder <- as.Date("3011-01-01")

parse_date_col <- function(x, col_name) {
  x_chr <- str_trim(as.character(x))
  d <- suppressWarnings(as.Date(x_chr, format = "%Y-%m-%d"))
  d <- if_else(is.na(d), suppressWarnings(as.Date(x_chr, format = "%m/%d/%Y")), d)
  
  unparsed <- !is.na(x_chr) & x_chr != "" & is.na(d)
  if (any(unparsed)) {
    warning(sprintf("%s: %d non-blank value(s) could not be parsed as a full date and were set to NA (first: '%s')",
                    col_name, sum(unparsed), x_chr[unparsed][1]),
            call. = FALSE)
  }
  
  if_else(!is.na(d) & d == placeholder, as.Date(NA), d)
}

# TRUE for month-only dates (YYYY-MM)
is_month_only <- function(x) {
  x_chr <- str_trim(as.character(x))
  !is.na(x_chr) & str_detect(x_chr, "^\\d{4}-\\d{1,2}$")
}

# Mid-month date for a month-only value "YYYY-MM": the day at or just before the midpoint
mid_month <- function(ym) {
  first <- as.Date(paste0(ym, "-01"))
  first + (ceiling(unname(days_in_month(first)) / 2) - 1)
}

# Check the mid-month dates for each month length
stopifnot(
  mid_month("2015-05") == as.Date("2015-05-16"),  # 31 days
  mid_month("2023-06") == as.Date("2023-06-15"),  # 30 days
  mid_month("2023-02") == as.Date("2023-02-14"),  # 28 days
  mid_month("2024-02") == as.Date("2024-02-15")   # 29 days (leap year)
)

# Complete month-only dates (YYYY-MM) as YYYY-MM-DD; full dates are returned unchanged
#   rule = "first": 1st of the month
#   rule = "mid":   middle of the month (mid_month)
complete_month_only <- function(x, rule = c("first", "mid")) {
  rule       <- match.arg(rule)
  x_chr      <- str_trim(as.character(x))
  month_only <- is_month_only(x_chr)
  
  if (any(month_only)) {
    ym <- x_chr[month_only]
    x_chr[month_only] <- if (rule == "first") {
      format(as.Date(paste0(ym, "-01")), "%Y-%m-%d")
    } else {
      format(mid_month(ym), "%Y-%m-%d")
    }
  }
  x_chr
}

# 1-year calendar anniversary of a date.
# %m+% rolls 29 February back to 28 February in non-leap years (instead of returning NA).
one_year_after <- function(d) d %m+% years(1)

# Check that the anniversary is a full year, including windows that span 29 February
stopifnot(
  one_year_after(as.Date("2023-03-15")) == as.Date("2024-03-15"),  # 366 days (spans 29 Feb 2024)
  one_year_after(as.Date("2025-03-15")) == as.Date("2026-03-15"),  # 365 days
  one_year_after(as.Date("2024-02-29")) == as.Date("2025-02-28")   # leap day rolls back
)

# Date is strictly before the reference date (never NA)
before_date <- function(date, ref_date) {
  !is.na(date) & !is.na(ref_date) & date < ref_date
}

# Date is on or before the 1-year anniversary of the reference date (never NA)
within_1yr_of <- function(date, ref_date) {
  !is.na(date) & !is.na(ref_date) & date <= one_year_after(ref_date)
}

# Format n (%) for table cells
fmt_pct <- function(n, denom) {
  if (denom == 0) return(sprintf("%d (NA)", n))
  sprintf("%d (%.1f%%)", n, n / denom * 100)
}

# Split a data set into All / ACT Yes / ACT No
split_by_act <- function(data) {
  list(
    all     = data,
    act_yes = filter(data, is_act_flag %in% TRUE),
    act_no  = filter(data, is_act_flag %in% FALSE)
  )
}

###############################
# Step 4: Create the completed actual PCD columns
###############################
df_raw <- df_raw %>%
  mutate(
    pcd_month_only                     = is_month_only(actual_primary_completion_date),
    actual_primary_completion_date_01  = complete_month_only(actual_primary_completion_date, rule = "first"),
    actual_primary_completion_date_mid = complete_month_only(actual_primary_completion_date, rule = "mid")
  )

###############################
# Step 5: Derive analysis variables
###############################
# pcd_col: which completed actual PCD column to use as the PCD anchor
derive_analysis_vars <- function(data, pcd_col) {
  data %>%
    mutate(
      # ACT status (accepts YES/NO or TRUE/FALSE; anything else is NA)
      is_act_chr  = str_to_upper(str_trim(as.character(is_act))),
      is_act_flag = case_when(
        is_act_chr %in% c("YES", "TRUE") ~ TRUE,
        is_act_chr %in% c("NO", "FALSE") ~ FALSE,
        TRUE                             ~ NA
      ),
      
      # Dates
      pub_date   = parse_date_col(Publication_Date_Prio_Elec,                  "Publication_Date_Prio_Elec"),
      pcd_date   = parse_date_col(.data[[pcd_col]],                            pcd_col),
      pcd_post   = parse_date_col(first_actual_primary_completion_posted_date, "first_actual_primary_completion_posted_date"),
      res_post   = parse_date_col(first_outcome_results_posted_date,           "first_outcome_results_posted_date"),
      ae_post    = parse_date_col(first_adverse_events_posted_date,            "first_adverse_events_posted_date"),
      proto_post = parse_date_col(first_protocol_posted_date,                  "first_protocol_posted_date"),
      sap_post   = parse_date_col(first_sap_posted_date,                       "first_sap_posted_date"),
      
      # Trial has an ACTUAL primary completion date (data checks and footnotes only;
      # the restricted population is pcd_prior_pub - see Step 7)
      has_actual_pcd = !is.na(pcd_date),
      
      # Section A: posted prior to journal publication
      pcd_prior_pub   = before_date(pcd_post,   pub_date),
      res_prior_pub   = before_date(res_post,   pub_date),
      ae_prior_pub    = before_date(ae_post,    pub_date),
      proto_prior_pub = before_date(proto_post, pub_date),
      sap_prior_pub   = before_date(sap_post,   pub_date),
      
      # Section B: posted within 1 year of journal publication
      pcd_1yr_pub   = within_1yr_of(pcd_post,   pub_date),
      res_1yr_pub   = within_1yr_of(res_post,   pub_date),
      ae_1yr_pub    = within_1yr_of(ae_post,    pub_date),
      proto_1yr_pub = within_1yr_of(proto_post, pub_date),
      sap_1yr_pub   = within_1yr_of(sap_post,   pub_date),
      
      # Section C: posted within 1 year of the actual primary completion date
      pcd_1yr_pcd   = within_1yr_of(pcd_post,   pcd_date),
      res_1yr_pcd   = within_1yr_of(res_post,   pcd_date),
      ae_1yr_pcd    = within_1yr_of(ae_post,    pcd_date),
      proto_1yr_pcd = within_1yr_of(proto_post, pcd_date),
      sap_1yr_pcd   = within_1yr_of(sap_post,   pcd_date)
    )
}

df_01  <- derive_analysis_vars(df_raw, "actual_primary_completion_date_01")
df_mid <- derive_analysis_vars(df_raw, "actual_primary_completion_date_mid")

###############################
# Step 6: Data checks
###############################
cat("\n=== DATA CHECKS ===\n")
cat(sprintf("Trials in data file: %d\n", nrow(df_01)))
cat(sprintf("  ACT Yes: %d | ACT No: %d | ACT status missing: %d\n",
            sum(df_01$is_act_flag %in% TRUE),
            sum(df_01$is_act_flag %in% FALSE),
            sum(is.na(df_01$is_act_flag))))
cat(sprintf("Missing publication date: %d\n", sum(is.na(df_01$pub_date))))
cat(sprintf("With an actual primary completion date: %d\n", sum(df_01$has_actual_pcd)))

# Actual PCD value vs date the ACTUAL status was first posted - these should agree
cat("\nActual PCD present (rows) vs first ACTUAL-status posted date present (columns):\n")
print(table(actual_pcd    = df_01$has_actual_pcd,
            actual_posted = !is.na(df_01$pcd_post),
            useNA = "ifany"))

# Month-only actual PCDs and their completed values
cat(sprintf("\nMonth-only actual primary completion dates (YYYY-MM): %d\n", sum(df_raw$pcd_month_only)))
print(df_raw %>%
        filter(pcd_month_only) %>%
        select(nct_id, actual_primary_completion_date,
               actual_primary_completion_date_01, actual_primary_completion_date_mid),
      n = Inf)

# Trials with an actual primary completion date must be the same under both month-only rules
# (data check only; the restricted population for Tables 2 and 4 is checked in Step 7)
stopifnot(identical(df_01$has_actual_pcd, df_mid$has_actual_pcd))

# Trials whose within-1-year-of-PCD results change between the 1st-of-month and mid-month PCD
pcd_flags <- c("pcd_1yr_pcd", "res_1yr_pcd", "ae_1yr_pcd", "proto_1yr_pcd", "sap_1yr_pcd")
pcd_rule_differs <- rowSums(as.matrix(df_01[pcd_flags]) != as.matrix(df_mid[pcd_flags])) > 0

cat(sprintf("\nTrials whose within-1-year-of-PCD results differ between 1st-of-month and mid-month PCD: %d\n",
            sum(pcd_rule_differs)))
if (any(pcd_rule_differs)) {
  print(df_01[pcd_rule_differs, c("nct_id", "actual_primary_completion_date")], n = Inf)
}

# Same-day postings: "prior to" uses date < reference date, so an item posted ON the publication
# (or study start) date would NOT count as prior. Count any such ties - none means "<" and "<="
# give the same results.
start_chk <- parse_date_col(df_01[[study_start_date_col]], study_start_date_col)
same_day <- tibble(
  item           = c("Actual PCD", "Results", "Adverse events", "Protocol", "SAP"),
  on_pub_date    = c(sum(df_01$pcd_post   == df_01$pub_date, na.rm = TRUE),
                     sum(df_01$res_post   == df_01$pub_date, na.rm = TRUE),
                     sum(df_01$ae_post    == df_01$pub_date, na.rm = TRUE),
                     sum(df_01$proto_post == df_01$pub_date, na.rm = TRUE),
                     sum(df_01$sap_post   == df_01$pub_date, na.rm = TRUE)),
  on_start_date  = c(NA, NA, NA,
                     sum(df_01$proto_post == start_chk, na.rm = TRUE),
                     sum(df_01$sap_post   == start_chk, na.rm = TRUE))
)
cat("\nItems first posted ON the publication date / study start date (ties):\n")
print(same_day)

# Results and adverse events posted on the same date for every trial?
cat(sprintf("Trials whose results and adverse events first-posted dates differ: %d\n",
            sum(xor(is.na(df_01$res_post), is.na(df_01$ae_post)) |
                  (!is.na(df_01$res_post) & !is.na(df_01$ae_post) & df_01$res_post != df_01$ae_post))))

###############################
# Step 7: Analysis populations
###############################
# Restricted population (Tables 2 and 4): RCTs whose ACTUAL primary completion date was posted
# on ClinicalTrials.gov prior to journal publication (pcd_prior_pub)

# Main analysis: month-only PCDs set to the 1st of the month
df_01_sens  <- df_01  %>% filter(pcd_prior_pub)

# Sensitivity analysis: month-only PCDs set to the middle of the month
df_mid_sens <- df_mid %>% filter(pcd_prior_pub)

# The restricted population does not depend on the month-only PCD rule
stopifnot(identical(df_01$pcd_prior_pub, df_mid$pcd_prior_pub))

###############################
# Step 8: Table construction
###############################
row_spec <- tribble(
  ~section,                                           ~var,              ~label,
  "Posted prior to journal publication",              "pcd_prior_pub",   "Actual Primary Completion Date",
  "Posted prior to journal publication",              "res_prior_pub",   "Results",
  "Posted prior to journal publication",              "ae_prior_pub",    "Adverse Events",
  "Posted prior to journal publication",              "proto_prior_pub", "Protocol",
  "Posted prior to journal publication",              "sap_prior_pub",   "SAP",
  
  "Posted within 1 year of journal publication",      "pcd_1yr_pub",     "Actual Primary Completion Date",
  "Posted within 1 year of journal publication",      "res_1yr_pub",     "Results",
  "Posted within 1 year of journal publication",      "ae_1yr_pub",      "Adverse Events",
  "Posted within 1 year of journal publication",      "proto_1yr_pub",   "Protocol",
  "Posted within 1 year of journal publication",      "sap_1yr_pub",     "SAP",
  
  "Posted within 1 year of primary completion date",  "pcd_1yr_pcd",     "Actual Primary Completion Date",
  "Posted within 1 year of primary completion date",  "res_1yr_pcd",     "Results",
  "Posted within 1 year of primary completion date",  "ae_1yr_pcd",      "Adverse Events",
  "Posted within 1 year of primary completion date",  "proto_1yr_pcd",   "Protocol",
  "Posted within 1 year of primary completion date",  "sap_1yr_pcd",     "SAP"
)

make_header <- function(h) tibble(Variable = h, All = "", ACT_Yes = "", ACT_No = "")

count_row <- function(groups, var, label) {
  tibble(
    Variable = label,
    All      = fmt_pct(sum(groups$all[[var]]),     nrow(groups$all)),
    ACT_Yes  = fmt_pct(sum(groups$act_yes[[var]]), nrow(groups$act_yes)),
    ACT_No   = fmt_pct(sum(groups$act_no[[var]]),  nrow(groups$act_no))
  )
}

build_table <- function(data) {
  groups <- split_by_act(data)
  map(unique(row_spec$section), function(sec) {
    spec <- filter(row_spec, section == sec)
    bind_rows(
      make_header(sec),
      bind_rows(map2(spec$var, spec$label, ~ count_row(groups, .x, .y)))
    )
  }) %>%
    bind_rows()
}

table_1 <- build_table(df_01)
table_2 <- build_table(df_01_sens)
###############################
# Sensitivity analyses (last two tables in the output): month-only actual PCDs set to the
# middle of the month instead of the 1st.
# Purpose: to check that using the middle of the month for month-only primary completion dates does
# not change the findings.
# Answer: it does not. Every count is identical to the Table and the Supplement (checked below); no
# trial's within-1-year-of-PCD result changes (Step 6).
###############################
table_3 <- build_table(df_mid)        # Sensitivity analysis (Table)
table_4 <- build_table(df_mid_sens)   # Sensitivity analysis (Supplement)

mid_month_same <- identical(table_1, table_3) && identical(table_2, table_4)
cat(sprintf("\nMid-month PCD changes any count (Sensitivity analyses vs Table / Supplement): %s\n",
            if (mid_month_same) "NO - all counts identical" else "YES - see tables"))

###############################
# Step 9: Footnotes (manuscript Table footnotes a, b and c), calculated for each table's population
###############################
# a: ACTs without adverse events posted within 1 year of the primary completion date, and how many of
#    these had submitted a certification or extension request (disp_first_submit_date present).
#    The count includes ACTs with no actual PCD and ACTs whose year after the PCD had not ended at
#    the data pull (data_pull_date); these are given in brackets.
# b: RCTs with the NIH as lead sponsor or collaborator (funder_sponsor = "NIH"), by ACT status.
# c: RCTs with an ACTUAL PCD posted before publication; the others; and, among the others, RCTs whose
#    Study Start Date is still "Estimated" and that have only 1 registration version.
compute_footnotes <- function(data) {
  groups <- split_by_act(data)
  act    <- groups$act_yes
  other  <- groups$act_no
  n_all  <- nrow(data)

  # a
  act_no_ae <- act %>% filter(!ae_1yr_pcd)
  n_ext     <- sum(!is.na(parse_date_col(act_no_ae$disp_first_submit_date, "disp_first_submit_date")))
  n_no_pcd  <- sum(!act_no_ae$has_actual_pcd)
  n_open    <- if (is.na(data_pull_date)) 0L else
    sum(act_no_ae$has_actual_pcd & one_year_after(act_no_ae$pcd_date) > data_pull_date)
  note_a <- sprintf(
    "a ACTs without adverse events posted within 1 year of primary completion date: %d (no actual primary completion date: %d; year not ended by %s: %d). Of these, certification or extension request: %d.",
    nrow(act_no_ae), n_no_pcd, format(data_pull_date, "%d %B %Y"), n_open, n_ext)

  # b
  is_nih <- function(d) str_to_upper(str_trim(as.character(d$funder_sponsor))) %in% "NIH"
  note_b <- sprintf("b NIH as lead sponsor or collaborator: ACTs %s; other RCTs %s.",
                    fmt_pct(sum(is_nih(act)), nrow(act)), fmt_pct(sum(is_nih(other)), nrow(other)))

  # c
  n_pcd_pub <- sum(data$pcd_prior_pub)
  others    <- data %>% filter(!pcd_prior_pub)
  n_est_one <- sum(str_to_upper(str_trim(others$start_date_type_update)) %in% "ESTIMATED" &
                     others$n_versions_listed %in% 1)
  note_c <- sprintf(
    "c Actual primary completion date posted before publication: %s; not posted: %s (of these, Study Start Date still Estimated and only 1 version: %d).",
    fmt_pct(n_pcd_pub, n_all), fmt_pct(nrow(others), n_all), n_est_one)

  # Terminated RCTs (Was_terminated = Yes), all RCTs and by ACT status
  is_term <- function(d) str_to_upper(str_trim(as.character(d$Was_terminated))) %in% "YES"
  note_term <- sprintf("Terminated RCTs: %d (ACTs %d; other RCTs %d).",
                       sum(is_term(data)), sum(is_term(act)), sum(is_term(other)))

  c(note_a, note_b, note_c, note_term)
}

footnotes_1 <- compute_footnotes(df_01)
footnotes_2 <- compute_footnotes(df_01_sens)
footnotes_3 <- compute_footnotes(df_mid)
footnotes_4 <- compute_footnotes(df_mid_sens)

# Trials behind the footnote counts (main analysis), for checking
act_no_ae_01 <- df_01 %>% filter(is_act_flag %in% TRUE, !ae_1yr_pcd)
cat("\nFootnote a - ACTs with no actual PCD:",
    paste(act_no_ae_01$nct_id[!act_no_ae_01$has_actual_pcd], collapse = ", "), "\n")
cat("Footnote a - ACTs whose year after the PCD had not ended:",
    paste(act_no_ae_01$nct_id[act_no_ae_01$has_actual_pcd &
                                one_year_after(act_no_ae_01$pcd_date) > data_pull_date], collapse = ", "), "\n")
cat("Footnote c - Study Start Date still Estimated, 1 version:",
    paste(df_01$nct_id[!df_01$pcd_prior_pub & str_to_upper(str_trim(df_01$start_date_type_update)) %in% "ESTIMATED" &
                         df_01$n_versions_listed %in% 1], collapse = ", "), "\n")

###############################
# Step 10: Print tables and footnotes to the console
###############################
title_tail <- "number and proportion of RCTs with information posted on ClinicalTrials.gov prior to journal publication, within 1 year of publication, and within 1 year of primary completion"

title_1 <- paste0("Table. Number and proportion of RCTs with information posted on ClinicalTrials.gov ",
                  "prior to journal publication, within 1 year of publication, and within 1 year of primary completion")
title_2 <- paste0("Supplement. Restricted to RCTs with an ACTUAL primary completion date prior to journal publication: ", title_tail)
title_3 <- paste0("Sensitivity analysis (Table). Month-only primary completion dates set to the middle of the month: ", title_tail)
title_4 <- paste0("Sensitivity analysis (Supplement). Restricted to RCTs with an ACTUAL primary completion date prior to journal publication, ",
                  "with month-only primary completion dates set to the middle of the month: ", title_tail)

print_table <- function(title, tab, footnotes) {
  cat("\n=== ", title, " ===\n", sep = "")
  print(tab, n = Inf)
  cat("Footnotes:\n")
  cat(paste0("  - ", footnotes), sep = "\n")
}

print_table(title_1, table_1, footnotes_1)
print_table(title_2, table_2, footnotes_2)
print_table(title_3, table_3, footnotes_3)
print_table(title_4, table_4, footnotes_4)

###############################
# Step 11: Format and save to Word
###############################
outer_border <- fp_border(color = "black", width = 1)
inner_border <- fp_border(color = "grey80", width = 0.5)

make_ft <- function(tab, data, title, footnotes) {
  groups <- split_by_act(data)
  
  flextable(tab) %>%
    set_header_labels(
      Variable = "Variable",
      All      = sprintf("All RCTs\n(N=%d)", nrow(groups$all)),
      ACT_Yes  = sprintf("ACT Yes\n(N=%d)",  nrow(groups$act_yes)),
      ACT_No   = sprintf("ACT No\n(N=%d)",   nrow(groups$act_no))
    ) %>%
    add_header_lines(title) %>%
    add_footer_lines(footnotes) %>%
    bold(part = "header") %>%
    bold(i = ~ All == "", part = "body") %>%
    fontsize(size = 10, part = "all") %>%
    fontsize(size = 8, part = "footer") %>%
    flextable::font(fontname = "Times New Roman", part = "all") %>%
    autofit() %>%
    border_outer(part = "all", border = outer_border) %>%
    border_inner_h(part = "body", border = inner_border) %>%
    align(j = c("All", "ACT_Yes", "ACT_No"), align = "center", part = "header") %>%
    align(j = c("All", "ACT_Yes", "ACT_No"), align = "center", part = "body") %>%
    bg(part = "header", bg = "#D9E1F2") %>%
    bg(i = ~ All == "", bg = "#F2F2F2", part = "body")
}

ft_1 <- make_ft(table_1, df_01,       title_1, footnotes_1)
ft_2 <- make_ft(table_2, df_01_sens,  title_2, footnotes_2)
ft_3 <- make_ft(table_3, df_mid,      title_3, footnotes_3)
ft_4 <- make_ft(table_4, df_mid_sens, title_4, footnotes_4)

doc <- read_docx() %>%
  body_add_flextable(ft_1) %>%
  body_add_break() %>%
  body_add_flextable(ft_2) %>%
  body_add_break() %>%
  body_add_flextable(ft_3) %>%
  body_add_break() %>%
  body_add_flextable(ft_4)

print(doc, target = output_file)
cat("\nSaved:", output_file, "\n")