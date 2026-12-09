######################################################################################################
# Title: Characteristics of included RCTs as described on ClinicalTrials.gov, by ACT status
# Purpose: Descriptive characteristics table (Reviewer comment: funding/sponsor type, intervention
#          category, phase, sample size, US vs multinational) for the 201 included RCTs.
# Date last updated: 12/09/2026 (files moved to the Clean code folder; no change to the analysis)
#
# Data source (Clean code folder): Posting_Update_CTG_trial_level_data_v3.csv
#
# Changes include:
#   - Reads one data file, Posting_Update_CTG_trial_level_data_v3.csv, which now also holds the trial
#     characteristics
#
######################################################################################################

library(tidyverse)
library(flextable)
library(officer)

###############################
# Setup - Define paths and filenames
###############################
# Entire file path to the folder that holds Posting_Update_CTG_trial_level_data_v3.csv; replace
# "ENTER_FILE_PATH" with it (use forward slashes, e.g. "C:/Users/yourname/Documents/Clean code").
# Outputs are saved in the same folder.
filepath    <- "ENTER_FILE_PATH"
data_file   <- file.path(filepath, "Posting_Update_CTG_trial_level_data_v3.csv")
output_file <- file.path(filepath, "Trial_characteristics_table_v3.docx")

###############################
# Load data (one row per RCT; trial characteristics are columns in the same file)
###############################
df <- read_csv(data_file, col_types = cols(.default = col_character()))

stopifnot(nrow(df) == 201, !anyDuplicated(df$nct_id), all(!is.na(df$pull_date)))

###############################
# Derive table variables
###############################
journal_names <- c(
  "Ann Intern Med"                         = "Annals of Internal Medicine",
  "BMJ (Clinical research ed.)"            = "The BMJ",
  "Dtsch Arztebl Int"                      = "Deutsches Ärzteblatt International",
  "JAMA"                                   = "JAMA",
  "Nat Med"                                = "Nature Medicine",
  "The National Medical Journal of India"  = "The National Medical Journal of India",
  "N Engl J Med"                           = "The New England Journal of Medicine",
  "PLoS medicine"                          = "PLoS Medicine",
  "Lancet"                                 = "The Lancet"
)

# Primary intervention category (hierarchical: a trial is assigned to the first category it has)
int_category <- function(types) {
  t <- str_split(types, ";")
  map_chr(t, function(x) case_when(
    any(x %in% c("DRUG", "BIOLOGICAL", "GENETIC", "COMBINATION_PRODUCT")) ~ "Drug or biological",
    any(x %in% c("DEVICE", "DIAGNOSTIC_TEST"))                              ~ "Device or diagnostic test",
    any(x %in% c("PROCEDURE", "RADIATION"))                                 ~ "Procedure or radiation",
    any(x == "BEHAVIORAL")                                                   ~ "Behavioral",
    any(x == "DIETARY_SUPPLEMENT")                                           ~ "Dietary supplement",
    TRUE                                                                     ~ "Other"
  ))
}

df <- df %>%
  mutate(
    group = if_else(str_to_upper(is_act) == "YES", "ACT", "Non-ACT"),

    # alphabetical ignoring "The", as in the completeness eTable
    journal = factor(journal_names[journal_book],
                     levels = unname(journal_names)[order(str_remove(unname(journal_names), "^The "))]),

    # NIH if NIH is lead sponsor or collaborator; otherwise lead sponsor class (network -> other)
    funder = factor(recode(funder_sponsor,
                           INDUSTRY = "Industry", NIH = "NIH", OTHER = "Other",
                           OTHER_GOV = "Other governmental organizations"),
                    levels = c("Industry", "NIH", "Other", "Other governmental organizations")),

    phase_cat = factor(case_when(
      phase %in% c("Early phase 1", "Phase 1", "Phase 1/2") ~ "Phase 1 or 1/2",
      phase %in% c("Phase 2")                                ~ "Phase 2",
      phase %in% c("Phase 2/3", "Phase 3")                   ~ "Phase 2/3 or 3",
      phase == "Phase 4"                                     ~ "Phase 4",
      phase == "Not applicable"                              ~ "Not applicable",
      TRUE                                                   ~ "Not reported"),
      levels = c("Phase 1 or 1/2", "Phase 2", "Phase 2/3 or 3", "Phase 4",
                 "Not applicable", "Not reported")),

    intervention = factor(int_category(intervention_types),
                          levels = c("Drug or biological", "Device or diagnostic test",
                                     "Procedure or radiation", "Behavioral",
                                     "Dietary supplement", "Other")),

    enrollment_n = as.numeric(enrollment),
    enroll_cat = factor(case_when(
      enrollment_n <  100  ~ "<100",
      enrollment_n <  500  ~ "100–499",
      enrollment_n < 1000  ~ "500–999",
      enrollment_n >= 1000 ~ "≥1000"),
      levels = c("<100", "100–499", "500–999", "≥1000")),

    n_countries = as.integer(n_countries),
    location = factor(case_when(
      has_us_site == "Yes" & n_countries == 1 ~ "United States only",
      has_us_site == "Yes" & n_countries >  1 ~ "United States and other countries",
      has_us_site == "No"  & n_countries == 1 ~ "One country outside the United States",
      has_us_site == "No"  & n_countries >  1 ~ "Multiple countries, none in the United States",
      TRUE                                    ~ "No locations listed"),
      levels = c("United States only", "United States and other countries",
                 "One country outside the United States",
                 "Multiple countries, none in the United States", "No locations listed")),

    # Trial status: terminated (Was_terminated = Yes) or completed
    status = factor(if_else(str_to_upper(str_trim(Was_terminated)) == "YES", "Terminated", "Completed"),
                    levels = c("Completed", "Terminated"))
  )

###############################
# Table helpers
###############################
groups <- list(All = df, ACT = filter(df, group == "ACT"), `Non-ACT` = filter(df, group == "Non-ACT"))
Ns     <- map_int(groups, nrow)

fmt_n <- function(n, N) sprintf("%d (%.1f%%)", n, 100 * n / N)

cat_rows <- function(var, header) {
  lv <- levels(df[[var]])
  lv <- lv[lv %in% unique(as.character(df[[var]]))]          # drop empty levels
  body <- map_dfr(lv, function(l) tibble(
    Characteristic = paste0("    ", l),
    All       = fmt_n(sum(groups$All[[var]]       == l, na.rm = TRUE), Ns["All"]),
    ACT       = fmt_n(sum(groups$ACT[[var]]       == l, na.rm = TRUE), Ns["ACT"]),
    `Non-ACT` = fmt_n(sum(groups$`Non-ACT`[[var]] == l, na.rm = TRUE), Ns["Non-ACT"])))
  bind_rows(tibble(Characteristic = header, All = "", ACT = "", `Non-ACT` = ""), body)
}

med_iqr <- function(x) {
  q <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  sprintf("%s (%s–%s)", format(round(q[2]), big.mark = ","),
          format(round(q[1]), big.mark = ","), format(round(q[3]), big.mark = ","))
}

###############################
# Build table
###############################
tab <- bind_rows(
  tibble(Characteristic = "RCTs (N)", All = as.character(Ns["All"]),
         ACT = as.character(Ns["ACT"]), `Non-ACT` = as.character(Ns["Non-ACT"])),
  cat_rows("journal",      "Journal of publication"),
  cat_rows("funder",       "Funder or sponsor type‡"),
  cat_rows("phase_cat",    "Phase"),
  cat_rows("intervention", "Intervention type¶"),
  tibble(Characteristic = "Enrollment, median (IQR)",
         All = med_iqr(groups$All$enrollment_n), ACT = med_iqr(groups$ACT$enrollment_n),
         `Non-ACT` = med_iqr(groups$`Non-ACT`$enrollment_n)),
  cat_rows("enroll_cat",   "Enrollment"),
  cat_rows("location",     "Trial locations"),
  cat_rows("status",       "Trial status")
)

cat("\n=== CHARACTERISTICS TABLE ===\n")
print(tab, n = Inf)

###############################
# Footnotes
###############################
n_est   <- sum(df$enrollment_type == "ESTIMATED", na.rm = TRUE)

footnotes <- c(
  sprintf("Characteristics as described on ClinicalTrials.gov (current record, accessed %s). Percentages are of the column total. ACT, applicable clinical trial.",
          format(as.Date(df$pull_date[1]), "%d %B %Y")),
  "‡ NIH if the National Institutes of Health was the lead sponsor or a collaborator; otherwise the lead sponsor class on ClinicalTrials.gov (networks classified as Other).",
  "¶ Trials listing more than one intervention type were assigned to the first applicable category in the order shown (drug or biological, device or diagnostic test, procedure or radiation, behavioral, dietary supplement, other); placebo and usual-care comparators are usually registered as drug or other.",
  sprintf("Enrollment is the actual enrollment, or the anticipated enrollment for %d RCTs whose records list an estimated enrollment.", n_est)
)

###############################
# Word output
###############################
bold_rows <- which(tab$All == "" | tab$Characteristic == "RCTs (N)" |
                     tab$Characteristic == "Enrollment, median (IQR)")

ft <- flextable(tab) %>%
  set_header_labels(Characteristic = "Characteristic",
                    All = "All RCTs", ACT = "Applicable clinical trials", `Non-ACT` = "Other RCTs") %>%
  add_header_lines("Characteristics of included RCTs as described on ClinicalTrials.gov") %>%
  bold(part = "header") %>%
  bold(i = bold_rows, j = 1, part = "body") %>%
  align(j = 2:4, align = "center", part = "all") %>%
  fontsize(size = 9, part = "all") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 1)) %>%
  border_inner_h(part = "body", border = fp_border(color = "grey85", width = 0.5)) %>%
  bg(part = "header", bg = "#D9E1F2") %>%
  width(j = 1, width = 3.2) %>% width(j = 2:4, width = 1.3)

for (fn in footnotes) ft <- add_footer_lines(ft, fn)
ft <- ft %>% fontsize(size = 8, part = "footer") %>%
  flextable::font(fontname = "Times New Roman", part = "footer")

doc <- read_docx() %>% body_add_flextable(ft)
print(doc, target = output_file)
cat("\nSaved:", output_file, "\n")
