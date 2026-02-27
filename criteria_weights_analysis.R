################################################################################
# PMCA (pDSS) — Criteria weights + respondent counts by stakeholder type
#
# Purpose
#   (1) Produce descriptive figures summarising how completed respondents (n = 25)
#       weighted the four evaluation criteria (the 4 Returns: Natural, Social,
#       Financial, Inspirational).
#   (2) Produce a summary table reporting the number of completed respondents per
#       stakeholder type (to document uneven group sizes transparently).
#
# Inputs (expected in INPUT/)
#   - users_modified_all_comments_english_status_completed.xlsx
#       Required columns (case-insensitive after clean_names()):
#         * ID
#         * Stakeholder_Type_WRT
#   - *_wgt.xlsx files (one per completed respondent)
#       Required columns (case-insensitive after clean_names()):
#         * Criterion
#         * Weight_value
#       Note: respondent ID is encoded in the filename, e.g. "fcorn(52)_wgt.xlsx"
#
# Outputs
#   Figures (saved to OUTPUT/FIGURES/ and printed in RStudio):
#     - FIG_weights_overall.png
#     - FIG_weights_by_stakeholder.png
#
#   Tables (saved to OUTPUT/TABLES/ and printed in console):
#     - TABLE_completed_respondents_by_stakeholder_type.csv
#     - TABLE_completed_respondents_by_stakeholder_type.xlsx
#     - TABLE_completed_respondents_by_stakeholder_type.png (optional; attempted)
#
# Plot design choices
#   - Overall plot: violin + boxplot (n = 25 per criterion supports density).
#   - By-stakeholder plot: points + median + IQR (robust for small n; avoids KDE).
#
# Notes on robustness
#   - A light ggplot2 theme is enforced to prevent inheritance from session-wide
#     themes (e.g., theme_dark()).
#   - PNG export for the gt table is optional and wrapped in tryCatch() because
#     it can fail when package versions are constrained (e.g., xfun).
################################################################################

# --- 0) Clean R environment ---------------------------------------------------
rm(list = ls())

# --- 1) Load packages ---------------------------------------------------------
library(tidyverse)  # data manipulation + ggplot2
library(readxl)     # .xlsx import
library(janitor)    # clean_names()
library(ggsci)      # palettes
library(scales)     # percent_format()
library(writexl)    # write_xlsx()
library(gt)         # formatted tables (PNG export attempted but optional)

# --- 2) Enforce consistent plotting style ------------------------------------
theme_set(theme_minimal(base_size = 16))

# --- 3) Define project directories -------------------------------------------
dir_input  <- "INPUT"
dir_output <- "OUTPUT"
dir_fig    <- file.path(dir_output, "FIGURES")
dir_tab    <- file.path(dir_output, "TABLES")

# Create folders only if missing (existing project structure is preserved).
if (!dir.exists(dir_output)) dir.create(dir_output, recursive = TRUE)
if (!dir.exists(dir_fig))    dir.create(dir_fig, recursive = TRUE)
if (!dir.exists(dir_tab))    dir.create(dir_tab, recursive = TRUE)

# --- 4) Define input paths ----------------------------------------------------
users_file <- file.path(dir_input, "users_modified_all_comments_english_status_completed.xlsx")
wgt_files  <- list.files(dir_input, pattern = "_wgt\\.xlsx$", full.names = TRUE)

if (length(wgt_files) == 0) {
  stop("No *_wgt.xlsx files found in INPUT/. Check file names and paths.")
}

# --- 5) Read users metadata (completed respondents only) ---------------------
users <- read_excel(users_file) %>%
  clean_names() %>%
  transmute(
    id = as.integer(id),
    stakeholder_type = as.character(stakeholder_type_wrt)
  ) %>%
  mutate(
    stakeholder_type = stringr::str_squish(stakeholder_type)
  )

# Strict check to match the declared completed sample size.
stopifnot(nrow(users) == 25)

# --- 6) Table: completed respondents by stakeholder type ---------------------
tab_counts <- users %>%
  count(stakeholder_type, name = "n_completed") %>%
  arrange(desc(n_completed), stakeholder_type) %>%
  mutate(share_completed = n_completed / sum(n_completed)) %>%
  mutate(share_completed = scales::percent(share_completed, accuracy = 1)) %>%
  rename(
    Stakeholder_type = stakeholder_type,
    Completed_respondents = n_completed,
    Share_of_completed = share_completed
  )

# Print to console (useful for copy/paste into reporting notes).
print(tab_counts)

# Save table outputs (CSV + XLSX are treated as primary deliverables).
write_csv(
  tab_counts,
  file.path(dir_tab, "TABLE_completed_respondents_by_stakeholder_type.csv")
)

writexl::write_xlsx(
  list("completed_respondents_by_type" = tab_counts),
  path = file.path(dir_tab, "TABLE_completed_respondents_by_stakeholder_type.xlsx")
)

# Optional: attempt a PNG export via gt (never allowed to stop the script).
png_path <- file.path(dir_tab, "TABLE_completed_respondents_by_stakeholder_type.png")

tryCatch({
  
  gt_table <- tab_counts %>%
    gt() %>%
    tab_header(
      title = "Completed respondents by stakeholder type",
      subtitle = "PMCA survey (completed questionnaires only)"
    ) %>%
    cols_label(
      Stakeholder_type = "Stakeholder type",
      Completed_respondents = "Completed respondents (n)",
      Share_of_completed = "Share of completed"
    ) %>%
    tab_options(
      table.font.size = px(14),
      heading.title.font.size = px(18),
      heading.subtitle.font.size = px(13)
    )
  
  gtsave(data = gt_table, filename = png_path)
  
}, error = function(e) {
  
  message(
    "PNG table export skipped (gt/gtsave dependency issue). ",
    "CSV and XLSX versions were created successfully. ",
    "Details: ", conditionMessage(e)
  )
  
})

# --- Simple Summary: number of completed respondents by stakeholder type -------------
users %>%
  count(stakeholder_type, name = "n_completed") %>%
  arrange(desc(n_completed)) %>%
  print()

# --- 7) Helper functions for *_wgt.xlsx files --------------------------------
extract_id_from_filename <- function(path) {
  fname <- basename(path)
  id_str <- stringr::str_match(fname, "\\((\\d+)\\)_wgt\\.xlsx$")[, 2]
  if (is.na(id_str)) stop(paste0("Cannot extract ID from filename: ", fname))
  as.integer(id_str)
}

read_one_wgt <- function(path) {
  df <- read_excel(path) %>%
    clean_names()
  
  if (!all(c("criterion", "weight_value") %in% names(df))) {
    stop(paste0(
      "Unexpected columns in ", basename(path),
      ". Found: ", paste(names(df), collapse = ", ")
    ))
  }
  
  df %>%
    transmute(
      id = extract_id_from_filename(path),
      criterion_raw = stringr::str_squish(as.character(criterion)),
      weight = as.numeric(weight_value)
    )
}

# --- 8) Read and merge weights (long format) ---------------------------------
wgt_long <- purrr::map_dfr(wgt_files, read_one_wgt)

criterion_map <- c(
  "Naturali"       = "Natural",
  "Sociali"        = "Social",
  "Finanziari"     = "Financial",
  "di Ispirazione" = "Inspirational",
  "Ispirazione"    = "Inspirational"
)

wgt_long <- wgt_long %>%
  inner_join(users, by = "id") %>%
  mutate(
    criterion = recode(criterion_raw, !!!criterion_map, .default = NA_character_),
    criterion = factor(criterion, levels = c("Natural", "Social", "Financial", "Inspirational")),
    stakeholder_type = factor(stakeholder_type)
  )

# Stop early if any criterion labels were not mapped.
if (any(is.na(wgt_long$criterion))) {
  bad_labels <- wgt_long %>%
    filter(is.na(criterion)) %>%
    distinct(criterion_raw) %>%
    pull(criterion_raw)
  
  stop(paste0(
    "Unmapped criterion labels detected: ",
    paste(bad_labels, collapse = " | "),
    ". Update criterion_map accordingly."
  ))
}

# --- 9) Integrity checks ------------------------------------------------------
# Each respondent should contribute exactly 4 rows (one per criterion).
chk_n <- wgt_long %>% count(id)
if (any(chk_n$n != 4)) {
  bad <- chk_n %>% filter(n != 4)
  stop(paste0("Some IDs do not have exactly 4 weights: ", paste(bad$id, collapse = ", ")))
}

# Weights should sum to ~1 per respondent (tolerating rounding).
chk_sum <- wgt_long %>%
  group_by(id) %>%
  summarise(sum_w = sum(weight, na.rm = TRUE), .groups = "drop")

if (any(abs(chk_sum$sum_w - 1) > 1e-6)) {
  warning("Some IDs have weights not summing exactly to 1 (possible rounding).")
}

# --- 10) Shared theme tweaks for improved readability -------------------------
theme_readable <- theme(
  axis.title.x = element_text(size = 15, margin = margin(t = 10)),
  axis.title.y = element_text(size = 15, margin = margin(r = 10)),
  axis.text.x  = element_text(size = 14),
  axis.text.y  = element_text(size = 13),
  plot.title    = element_text(size = 20, face = "bold"),
  plot.subtitle = element_text(size = 14, margin = margin(b = 10)),
  panel.grid.minor = element_blank(),
  strip.text = element_text(size = 14, face = "bold", colour = "grey15"),
  legend.position = "none",
  plot.title.position = "plot"
)

# --- 11) Plot A: Overall distributions (violin + boxplot) ---------------------
p_overall <- ggplot(wgt_long, aes(x = criterion, y = weight, fill = criterion)) +
  geom_violin(trim = FALSE, alpha = 0.75, color = NA) +
  geom_boxplot(width = 0.18, outlier.alpha = 0.25, linewidth = 0.45) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  ggsci::scale_fill_npg() +
  labs(
    x = NULL,
    y = "Normalised weight",
    title = "Importance weights assigned to the four Returns",
    subtitle = "Completed respondents only (n = 25)"
  ) +
  theme_readable

# Print to RStudio Plots pane.
print(p_overall)

# Save to OUTPUT/FIGURES.
ggsave(
  filename = file.path(dir_fig, "FIG_weights_overall.png"),
  plot = p_overall,
  width = 13, height = 7, dpi = 320, bg = "white"
)

# --- 12) Plot B: By stakeholder type (points + median + IQR) ------------------
p_by_type <- ggplot(wgt_long, aes(x = criterion, y = weight, color = criterion)) +
  geom_point(
    position = position_jitter(width = 0.10, height = 0),
    alpha = 0.55,
    size = 2.0,
    shape = 16
  ) +
  stat_summary(
    fun.data = function(x) {
      tibble(
        y = median(x, na.rm = TRUE),
        ymin = unname(quantile(x, 0.25, na.rm = TRUE)),
        ymax = unname(quantile(x, 0.75, na.rm = TRUE))
      )
    },
    geom = "errorbar",
    width = 0.22,
    linewidth = 0.85,
    alpha = 0.95
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 3.6,
    alpha = 0.98,
    shape = 18
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  ggsci::scale_color_npg() +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  labs(
    x = NULL,
    y = "Normalised weight",
    title = "Importance weights by stakeholder type",
    subtitle = "Circles show individuals; bars show IQR; diamonds show the median"
  ) +
  theme_readable

# Print to RStudio Plots pane.
print(p_by_type)

# Save to OUTPUT/FIGURES.
ggsave(
  filename = file.path(dir_fig, "FIG_weights_by_stakeholder.png"),
  plot = p_by_type,
  width = 15, height = 9, dpi = 320, bg = "white"
)

################################################################################
# End of script
################################################################################


