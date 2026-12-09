######################################################################################################
# Title: Cumulative Posting of Adverse Events After Journal Publication (v3)
# Purpose: Generates a figure of the cumulative proportion of RCTs with adverse events posted on
#          ClinicalTrials.gov, from 365 days before to 1 year after journal publication,
#          stratified by ACT status
#
# Changes include (from v2, Survival_results_post_date_v2.R):
#   - Data: Posting_Update_CTG_trial_level_data_v3.csv. The adverse events posting date is
#     first_adverse_events_posted_date (ClinicalTrials.gov version history), the same date used
#     in the tables
#   - "Within 1 year" ends on the 1-year calendar anniversary of publication (date %m+% years(1)),
#     matching the tables. For this sample every window is 365 days
#   - No main title in the image (the title goes in the figure legend)
#   - Axis labels changed; "Publication date" labels the x-axis below the 0 tick (no label inside
#     the plot); number-at-risk table removed
#   - "Median" replaced by "Day by which 50% had posted": the first day on which the cumulative
#     proportion of RCTs with adverse events posted reached 50%, computed directly from the
#     posting dates. Shown as text with a bold heading and no box
#   - Group labels match the manuscript: "ACTs" and "Other RCTs" (v2: "ACT" / "Non-ACT");
#     legend shows N per group
#   - Censoring marks and 95% confidence bands removed (reviewer comment)
#
# Notes:
#   - Every RCT is followed from 365 days before to 1 year after publication, so the curve is the
#     cumulative proportion of all RCTs in the group (no trial leaves the denominator early)
#   - RCTs that posted adverse events more than 365 days before publication are counted at the
#     left edge of the figure (day -365)
#
# Date last updated: 12/09/2026
######################################################################################################

library(tidyverse)
library(lubridate)
library(survival)
library(survminer)

###############################
# Step 1: Setup - Define paths and filenames
###############################
# Entire file path to the folder that holds Posting_Update_CTG_trial_level_data_v3.csv; replace
# "ENTER_FILE_PATH" with it (use forward slashes, e.g. "C:/Users/yourname/Documents/Clean code").
# Outputs are saved in the same folder.
filepath    <- "ENTER_FILE_PATH"
data_file   <- file.path(filepath, "Posting_Update_CTG_trial_level_data_v3.csv")
output_name <- "Cumulative_AE_posting_after_publication_v3.png"

# Figure window (days from journal publication)
x_min_orig <- -365

###############################
# Step 2: Load data and check columns
###############################
df_raw <- read_csv(data_file, show_col_types = FALSE)

required_cols <- c("nct_id", "is_act", "Publication_Date_Prio_Elec",
                   "first_adverse_events_posted_date")

missing_required <- setdiff(required_cols, names(df_raw))
if (length(missing_required) > 0) {
  stop("Required column(s) not found in data file: ",
       paste(missing_required, collapse = ", "))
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

# 1-year calendar anniversary of a date (same definition as the timeliness tables).
# %m+% rolls 29 February back to 28 February in non-leap years (instead of returning NA).
one_year_after <- function(d) d %m+% years(1)

# First day (relative to publication) on which the cumulative proportion posted reached 50%.
# Returns NA if 50% was not reached within the window.
day_50_posted <- function(data) {
  n_needed     <- ceiling(nrow(data) / 2)
  event_times  <- sort(data$time[data$event == 1])
  if (length(event_times) >= n_needed) event_times[n_needed] else NA_real_
}

# Text for the "Day by which 50% had posted" lines
fmt_day50 <- function(group, day, max_day) {
  if (is.na(day)) {
    sprintf("%s: 50%% not reached by day %d", group, as.integer(max_day))
  } else {
    sprintf("%s: day %d", group, as.integer(day))
  }
}

###############################
# Step 4: Prepare data
# time  = days from publication to adverse events posting (if posted within 1 year),
#         otherwise days from publication to the 1-year anniversary
# event = 1 if adverse events were posted on or before the 1-year anniversary of publication
###############################
df <- df_raw %>%
  mutate(
    pub_date    = parse_date_col(Publication_Date_Prio_Elec,       "Publication_Date_Prio_Elec"),
    ae_post     = parse_date_col(first_adverse_events_posted_date, "first_adverse_events_posted_date"),
    
    is_act_flag = str_to_upper(str_trim(as.character(is_act))) == "YES",
    # Group labels as in the manuscript ("ACTs" / "Other RCTs")
    act_label   = factor(if_else(is_act_flag, "ACTs", "Other RCTs"), levels = c("ACTs", "Other RCTs")),
    
    window_end  = one_year_after(pub_date),
    window_days = as.numeric(window_end - pub_date),
    
    posted_1yr  = !is.na(ae_post) & !is.na(pub_date) & ae_post <= window_end,
    time        = if_else(posted_1yr, as.numeric(ae_post - pub_date), window_days),
    event       = as.integer(posted_1yr)
  )

# Data checks
if (any(is.na(df$pub_date)))  stop("Some trials are missing a publication date.")
if (any(is.na(df$act_label))) stop("Some trials are missing ACT status.")

x_max_orig <- max(df$window_days)   # 365 for this sample (no window spans 29 February)

cat("\n=== DATA CHECKS ===\n")
cat(sprintf("Trials: %d (ACTs %d; Other RCTs %d)\n",
            nrow(df), sum(df$act_label == "ACTs"), sum(df$act_label == "Other RCTs")))
cat(sprintf("1-year window lengths (days): %s\n",
            paste(sort(unique(df$window_days)), collapse = ", ")))

###############################
# Step 5: Day by which 50% had posted
###############################
day50_act    <- day_50_posted(filter(df, act_label == "ACTs"))
day50_nonact <- day_50_posted(filter(df, act_label == "Other RCTs"))

###############################
# Step 6: Generate figure
###############################
plot_cumulative <- function(data, title, output_name) {
  
  # Shift time so the figure starts at day -365 (day -365 -> 0 on the shifted scale).
  # RCTs that posted more than 365 days before publication are placed at the left edge.
  time_offset <- x_min_orig
  
  plot_df <- data %>%
    mutate(
      time_shifted = time - time_offset,
      time_shifted = if_else(time_shifted < 0, 0.5, time_shifted)
    )
  
  fit <- survfit(Surv(time_shifted, event) ~ act_label, data = plot_df)
  
  x_breaks_orig    <- c(-365, -180, 0, 180, 365)
  x_breaks_shifted <- x_breaks_orig - time_offset
  xlim_left        <- 0
  xlim_right       <- x_max_orig - time_offset
  pub_shifted      <- 0 - time_offset
  
  legend_labs <- c(sprintf("ACTs (N = %d)",       sum(data$act_label == "ACTs")),
                   sprintf("Other RCTs (N = %d)", sum(data$act_label == "Other RCTs")))
  
  # ── Main plot ─────────────────────────────────────────────────────────────
  p <- ggsurvplot(
    fit,
    data             = plot_df,
    fun              = "event",
    conf.int         = FALSE,   # no 95% confidence bands
    size             = 1,
    censor           = FALSE,
    palette          = c("black", "#2166ac"),
    legend.title     = "",
    legend.labs      = legend_labs,
    xlab             = "Days from journal publication",
    ylab             = "Cumulative proportion of RCTs with adverse events posted (%)",
    title            = NULL,    # no main title (title is in the figure legend)
    ylim             = c(0, 1),
    xlim             = c(xlim_left, xlim_right),
    break.x.by       = 180,
    axes.offset      = FALSE,
    risk.table       = FALSE,
    surv.median.line = "none",
    ggtheme          = theme_classic(base_size = 12) +
      theme(
        panel.grid.major.y = element_line(color = "grey90", linewidth = 0.4),
        plot.title         = element_text(face = "bold", hjust = 0.5, size = 13),
        legend.position    = "top",
        legend.key.width   = unit(1.2, "cm"),
        axis.text          = element_text(size = 10),
        axis.title         = element_text(size = 11),
        plot.margin        = margin(5.5, 20, 5.5, 5.5)   # room for the "365" axis label
      )
  )
  
  p$plot <- p$plot +
    # "Publication date" labels the x-axis below the 0 tick
    scale_x_continuous(
      breaks = x_breaks_shifted,
      labels = if_else(x_breaks_orig == 0, "0\nPublication date", as.character(x_breaks_orig)),
      expand = expansion(add = c(0, 0))
    ) +
    scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.25),
      labels = paste0(seq(0, 100, 25), "%"),
      expand = expansion(add = c(0, 0.02))
    ) +
    coord_cartesian(xlim = c(xlim_left, xlim_right), clip = "off") +
    # Publication date (vertical line; labelled on the x-axis)
    geom_vline(xintercept = pub_shifted, linetype = "solid",
               color = "grey60", linewidth = 0.5) +
    # 50% reference line
    geom_hline(yintercept = 0.5, linetype = "dashed",
               color = "black", linewidth = 0.5)
  
  # Drop line from 50% to the x-axis for each group that reached 50%
  if (!is.na(day50_act) && day50_act >= x_min_orig) {
    p$plot <- p$plot +
      annotate("segment", x = day50_act - time_offset, xend = day50_act - time_offset,
               y = 0.5, yend = 0, linetype = "dashed", color = "black", linewidth = 0.5)
  }
  if (!is.na(day50_nonact) && day50_nonact >= x_min_orig) {
    p$plot <- p$plot +
      annotate("segment", x = day50_nonact - time_offset, xend = day50_nonact - time_offset,
               y = 0.5, yend = 0, linetype = "dashed", color = "#2166ac", linewidth = 0.5)
  }
  
  # "Day by which 50% had posted" text (top left): bold heading, no box
  day50_lines <- paste(
    fmt_day50("ACTs",       day50_act,    x_max_orig),
    fmt_day50("Other RCTs", day50_nonact, x_max_orig),
    sep = "\n"
  )

  p$plot <- p$plot +
    annotate("text",
             x = xlim_left + 15, y = 0.95,
             label = "Day by which 50% had posted",
             hjust = 0, vjust = 1, size = 3.5, fontface = "bold", color = "black") +
    annotate("text",
             x = xlim_left + 15, y = 0.895,
             label = day50_lines,
             hjust = 0, vjust = 1, size = 3.5, lineheight = 1.3, color = "black")
  
  ggsave(file.path(filepath, output_name),
         p$plot, width = 10, height = 6, dpi = 300)
  
  cat("\nSaved:", file.path(filepath, output_name), "\n")
  
  invisible(fit)
}

fit <- plot_cumulative(df,
                       NULL,   # no main title
                       output_name)

###############################
# Step 7: Numbers for the figure legend
###############################
cat("\n=== FIGURE LEGEND NUMBERS ===\n")

# 7a: Day by which 50% had posted
cat("\nDay by which 50% had posted:\n")
cat("  ", fmt_day50("ACTs",       day50_act,    x_max_orig), "\n")
cat("  ", fmt_day50("Other RCTs", day50_nonact, x_max_orig), "\n")

# 7b: Posted within 1 year of publication (end of the curve) - should match the
#     "Adverse Events" row under "Posted within 1 year of journal publication" in Table 1
posted_1yr_summary <- df %>%
  group_by(act_label) %>%
  summarise(
    n_total    = n(),
    n_posted   = sum(event),
    pct_posted = round(100 * n_posted / n_total, 1),
    .groups    = "drop"
  )
cat("\nPosted within 1 year of publication:\n")
print(posted_1yr_summary)

# 7c: RCTs that posted adverse events more than 365 days before publication
#     (counted at the left edge of the figure)
gt365_before <- df %>%
  mutate(days_from_pub = as.numeric(ae_post - pub_date)) %>%
  filter(!is.na(days_from_pub) & days_from_pub < x_min_orig)

cat(sprintf("\nRCTs with adverse events posted >365 days before publication: %d\n", nrow(gt365_before)))
cat(sprintf("  ACTs:       %d\n", sum(gt365_before$act_label == "ACTs")))
cat(sprintf("  Other RCTs: %d\n", sum(gt365_before$act_label == "Other RCTs")))
if (nrow(gt365_before) > 0) {
  cat(sprintf("  Range:   %d to %d days before publication\n",
              as.integer(abs(max(gt365_before$days_from_pub))),
              as.integer(abs(min(gt365_before$days_from_pub)))))
}

# 7d: Other RCTs - did any post after day 180? (manuscript legend: "none after day 180")
nonact_180 <- df %>%
  filter(act_label == "Other RCTs", event == 1) %>%
  summarise(
    n_posted     = n(),
    latest_day   = max(time),
    none_after_180 = all(time <= 180)
  )
cat(sprintf("\nOther RCTs posted within 1 year: %d; latest posting on day %d; none after day 180: %s\n",
            nonact_180$n_posted, as.integer(nonact_180$latest_day), nonact_180$none_after_180))