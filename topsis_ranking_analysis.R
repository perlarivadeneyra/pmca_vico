################################################################################
# PMCA (pDSS) — TOPSIS rankings analysis from *_opt.xlsx files (completed only)
#
# Purpose
#   This script reads the TOPSIS results produced by pDSS for each COMPLETED
#   respondent (one *_opt.xlsx file per respondent), merges these results with
#   respondent metadata (stakeholder type), translates option names from Italian
#   to English (using the same canonical vocabulary used in the evaluation-matrix
#   script), and generates a set of complementary, descriptive plots to support
#   reporting in the PMCA deliverable.
#
# Focus
#   Completed questionnaires only (n = 25), as documented in:
#     users_modified_all_comments_english_status_completed.xlsx
#
# Inputs (expected in INPUT/)
#   - users_modified_all_comments_english_status_completed.xlsx
#       Required columns (after clean_names()):
#         * id
#         * stakeholder_type_wrt
#   - *_opt.xlsx files (one per completed respondent; ID encoded in filename)
#       Example: "Alessandra(8)_opt.xlsx"
#       TOPSIS results are stored in the SECOND sheet (TOPSIS_SHEET = 2):
#         columns: Option-name, Ranking, Score (if any)
#       Note: option names in Italian must be translated to English.
#
# Outputs (saved to OUTPUT/FIGURES/ and printed in RStudio):
#   (A) Overall distribution of TOPSIS scores by option (box + points)
#   (B) TOPSIS score by option and stakeholder type (facets)
#   (C) Rank-1 (top choice) share by stakeholder type (overlap / convergence)
#   (D) Heatmap: within-stakeholder median TOPSIS scores (options × groups)
#   (E) Similarity heatmap across stakeholder types (Spearman correlation of
#       stakeholder-specific option median TOPSIS-score profiles)
#
# Design notes
#   - This is descriptive: it reports observed score/rank patterns.
#   - Option labels are strictly mapped and the script stops if unmapped labels
#     are found (prevents silent mislabelling).
#   - Score parsing is robust to Excel locale issues:
#       * If the score column is numeric -> kept as-is (e.g., 0.731).
#       * If the score column is text -> tries both comma and dot decimals,
#         choosing the variant that yields more values in [0,1].
#
# Plot styling
#   - Consistent with previous scripts:
#       * theme_minimal(base_size = 16) + readable theme tweaks
#       * ggsci palette (npg) for categorical colours
#       * readable axis labels; long option names handled via short abbreviations
################################################################################

rm(list = ls())

# --- 1) Packages --------------------------------------------------------------
library(tidyverse)
library(readxl)
library(janitor)
library(ggsci)
library(scales)
library(viridis)

# --- 2) Plot style ------------------------------------------------------------
theme_set(theme_minimal(base_size = 16))

theme_readable <- theme(
  axis.title.x = element_text(size = 15, margin = margin(t = 10)),
  axis.title.y = element_text(size = 15, margin = margin(r = 10)),
  axis.text.x  = element_text(size = 13),
  axis.text.y  = element_text(size = 13),
  plot.title    = element_text(size = 20, face = "bold"),
  plot.subtitle = element_text(size = 14, margin = margin(b = 10)),
  panel.grid.minor = element_blank(),
  strip.text = element_text(size = 14, face = "bold", colour = "grey15"),
  legend.title = element_text(size = 13),
  legend.text  = element_text(size = 12),
  plot.title.position = "plot",
  plot.margin = margin(t = 10, r = 10, b = 20, l = 10)
)

# Helper: wrap short option labels if needed (kept generous to avoid clutter)
wrap_short <- function(x) stringr::str_wrap(x, width = 14)

# --- 3) Directories -----------------------------------------------------------
dir_input  <- "INPUT"
dir_output <- "OUTPUT"
dir_fig    <- file.path(dir_output, "FIGURES")

if (!dir.exists(dir_output)) dir.create(dir_output, recursive = TRUE)
if (!dir.exists(dir_fig))    dir.create(dir_fig, recursive = TRUE)

# --- 4) Inputs ----------------------------------------------------------------
users_file <- file.path(dir_input, "users_modified_all_comments_english_status_completed.xlsx")

# TOPSIS files convention (as provided): *_opt.xlsx
topsis_files <- list.files(dir_input, pattern = "_opt\\.xlsx$", full.names = TRUE)

if (length(topsis_files) == 0) {
  stop("No *_opt.xlsx TOPSIS files found in INPUT/. Check filenames and paths.")
}

# In pDSS exports, TOPSIS is in the 2nd sheet (as specified by the user).
TOPSIS_SHEET <- 2

# --- 5) Users metadata (completed respondents) --------------------------------
# The same metadata source used in the evaluation-matrix script is used here
# to ensure perfect consistency of stakeholder categorisation.
users <- read_excel(users_file) %>%
  clean_names() %>%
  transmute(
    id = as.integer(id),
    stakeholder_type = as.character(stakeholder_type_wrt)
  ) %>%
  mutate(stakeholder_type = stringr::str_squish(stakeholder_type))

# The completed sample size is expected to be exactly 25.
stopifnot(nrow(users) == 25)

# Stakeholder ordering is kept consistent with the order used previously.
stakeholder_levels <- users %>%
  distinct(stakeholder_type) %>%
  pull(stakeholder_type)

# --- 6) ID extraction from *_opt.xlsx filename --------------------------------
# Example: "Alessandra(8)_opt.xlsx" -> id = 8
extract_id_from_filename <- function(path) {
  fname <- basename(path)
  id_str <- stringr::str_match(fname, "\\((\\d+)\\)_opt\\.xlsx$")[, 2]
  if (is.na(id_str)) stop(paste0("Cannot extract ID from filename: ", fname))
  as.integer(id_str)
}

# --- 7) Read one TOPSIS file (simple, explicit parsing) -----------------------
# The TOPSIS sheet is assumed to contain at least:
#   - an option column (Option-name)
#   - a ranking column (Ranking)
#   - optionally a score column (Score)
#
# Column names can vary slightly. Therefore, columns are detected by keywords,
# after applying clean_names().
read_one_topsis <- function(path, sheet = 2) {
  
  df <- read_excel(path, sheet = sheet) %>%
    clean_names()
  
  # Identify likely columns by name patterns.
  # Option column: contains "option" (or "alternative")
  opt_col <- names(df)[stringr::str_detect(names(df), "option|alternative")]
  # Ranking column: contains "rank"
  rank_col <- names(df)[stringr::str_detect(names(df), "rank")]
  # Score column: contains "score" (if present)
  score_col <- names(df)[stringr::str_detect(names(df), "score")]
  
  if (length(opt_col) == 0) stop(paste0("Option column not found in: ", basename(path)))
  if (length(rank_col) == 0) stop(paste0("Ranking column not found in: ", basename(path)))
  
  # If multiple matches exist (rare), take the first match to keep behaviour deterministic.
  opt_col  <- opt_col[1]
  rank_col <- rank_col[1]
  score_col <- if (length(score_col) == 0) NA_character_ else score_col[1]
  
  # --- Robust score parsing ---------------------------------------------------
  # The most common issue is locale/decimal interpretation:
  #   - If Excel imported as numeric: keep values as-is (e.g., 0.731).
  #   - If imported as text: parse both comma and dot decimals and choose the
  #     variant that yields more values in [0,1].
  score_raw <- NA_real_
  
  if (!is.na(score_col)) {
    
    v <- df[[score_col]]
    
    if (is.numeric(v)) {
      score_raw <- as.numeric(v)
    } else {
      v_chr <- as.character(v)
      
      s_comma <- readr::parse_number(v_chr, locale = readr::locale(decimal_mark = ","))
      s_dot   <- readr::parse_number(v_chr, locale = readr::locale(decimal_mark = "."))
      
      n01_comma <- sum(!is.na(s_comma) & s_comma >= 0 & s_comma <= 1)
      n01_dot   <- sum(!is.na(s_dot)   & s_dot   >= 0 & s_dot   <= 1)
      
      score_raw <- if (n01_dot >= n01_comma) s_dot else s_comma
    }
  }
  
  tibble(
    id = extract_id_from_filename(path),
    file_name = basename(path),
    option_raw = as.character(df[[opt_col]]),
    rank_raw   = suppressWarnings(as.integer(df[[rank_col]])),
    score_raw  = score_raw
  )
}

# --- 8) Read all TOPSIS files into one long table -----------------------------
# A simple loop-like approach is used (map_dfr) but without nested custom objects.
topsis_raw <- purrr::map_dfr(topsis_files, ~ read_one_topsis(.x, sheet = TOPSIS_SHEET))

# Keep completed respondents only (same principle as evaluation-matrix script).
topsis_raw <- topsis_raw %>%
  inner_join(users, by = "id")

# --- 9) Option label mapping: Italian -> English (canonical) -------------------
# Full English option names (must match the vocabulary used previously).
option_map_full <- c(
  "Gestione attuale" = "Current management (BAU)",
  "Ottimizzazione dell inerbimento nei noccioleti" = "Grassing optimisation in hazelnut groves",
  "Azioni di conservazione e ripristino ambientale" = "Environmental conservation and restoration actions",
  "Passeggiata naturalistica" = "Nature trail"
)

# Short abbreviations for plotting (as requested).
# These should be explained in figure captions in the deliverable.
option_map_short <- c(
  "Current management (BAU)" = "BAU",
  "Grassing optimisation in hazelnut groves" = "Grassing opt.",
  "Environmental conservation and restoration actions" = "Restoration",
  "Nature trail" = "Nature trail"
)

# Canonical factor levels (full and short), in the same order used previously.
option_levels_full <- c(
  "Current management (BAU)",
  "Grassing optimisation in hazelnut groves",
  "Environmental conservation and restoration actions",
  "Nature trail"
)

option_levels_short <- c("BAU", "Grassing opt.", "Restoration", "Nature trail")

# Apply translation and factor definitions.
topsis <- topsis_raw %>%
  mutate(
    option_full = recode(stringr::str_squish(option_raw), !!!option_map_full, .default = NA_character_)
  )

# Stop if any option label is not mapped (prevents NA categories in plots).
if (any(is.na(topsis$option_full))) {
  bad <- topsis %>% filter(is.na(option_full)) %>% distinct(option_raw) %>% pull(option_raw)
  stop(paste0("Unmapped option labels detected in TOPSIS files: ", paste(bad, collapse = " | ")))
}

topsis <- topsis %>%
  mutate(
    option_short = recode(option_full, !!!option_map_short, .default = NA_character_),
    stakeholder_type = factor(stakeholder_type, levels = stakeholder_levels),
    option_full  = factor(option_full, levels = option_levels_full),
    option_short = factor(option_short, levels = option_levels_short),
    rank  = as.integer(rank_raw),
    score = as.numeric(score_raw)
  )

# --- 10) Integrity checks -----------------------------------------------------
# Each respondent is expected to provide 4 options with rank 1..4.
chk <- topsis %>%
  group_by(id) %>%
  summarise(
    n_rows = n(),
    n_rank_na = sum(is.na(rank)),
    .groups = "drop"
  )

if (any(chk$n_rows != 4 | chk$n_rank_na > 0)) {
  warning(
    "Some respondents do not have 4 TOPSIS rows and/or have missing ranks. ",
    "This may reflect incomplete exports. Inspect IDs: ",
    paste(chk$id[chk$n_rows != 4 | chk$n_rank_na > 0], collapse = ", ")
  )
}

# --- 11) Plot A: Overall TOPSIS score distribution by option ------------------
# This plot is useful to show whether one option systematically receives higher
# TOPSIS scores across respondents (distributional view).
if (all(is.na(topsis$score))) {
  message("TOPSIS score column is entirely NA. Plots using scores will be skipped.")
} else {
  
  pA <- ggplot(topsis, aes(x = option_short, y = score, colour = option_short)) +
    geom_boxplot(width = 0.55, outlier.shape = NA, linewidth = 0.8) +
    geom_jitter(width = 0.10, height = 0, size = 2.6, alpha = 0.85, show.legend = FALSE) +
    ggsci::scale_color_npg() +
    labs(
      x = NULL,
      y = "TOPSIS score",
      title = "Overall TOPSIS scores by management alternative",
      subtitle = "Points represent individual respondents; boxplots summarise the distribution across completed respondents"
    ) +
    theme_readable +
    theme(axis.text.x = element_text(size = 13))
  
  print(pA)
  
  ggsave(
    filename = file.path(dir_fig, "FIG_topsisA_score_distribution_overall.png"),
    plot = pA,
    width = 12, height = 6.5, dpi = 320, bg = "white"
  )
}

# --- 12) Plot B: TOPSIS score by stakeholder type (faceted) -------------------
# This plot supports inter-group comparisons in option evaluation AFTER TOPSIS
# aggregation (scores), while still showing within-group dispersion.
if (!all(is.na(topsis$score))) {
  
  pB <- ggplot(topsis, aes(x = option_short, y = score, colour = option_short)) +
    geom_point(
      position = position_jitter(width = 0.10, height = 0),
      size = 2.7, alpha = 0.9, show.legend = FALSE
    ) +
    stat_summary(
      fun = median,
      geom = "crossbar",
      width = 0.55,
      linewidth = 0.8,
      colour = "grey10"
    ) +
    ggsci::scale_color_npg() +
    facet_wrap(~ stakeholder_type, ncol = 3) +
    labs(
      x = NULL,
      y = "TOPSIS score",
      title = "TOPSIS scores by stakeholder type",
      subtitle = "Dots are respondent scores; horizontal bars indicate the within-group median"
    ) +
    theme_readable +
    theme(
      axis.text.x = element_text(size = 12),
      panel.spacing = unit(1.0, "lines")
    )
  
  print(pB)
  
  ggsave(
    filename = file.path(dir_fig, "FIG_topsisB_scores_by_stakeholder.png"),
    plot = pB,
    width = 16, height = 9.5, dpi = 320, bg = "white"
  )
}

# --- 13) Plot C: Share of Rank-1 choices by stakeholder type ------------------
# This plot is a clean way to show convergence/divergence in "top choice"
# across stakeholder groups, independently of score magnitude.
rank1 <- topsis %>%
  filter(rank == 1) %>%
  group_by(stakeholder_type, option_short) %>%
  summarise(n = n(), .groups = "drop")

n_by_type <- topsis %>%
  group_by(stakeholder_type) %>%
  summarise(n_type = n_distinct(id), .groups = "drop")

rank1_share <- rank1 %>%
  left_join(n_by_type, by = "stakeholder_type") %>%
  mutate(share = n / n_type)

pC <- ggplot(rank1_share, aes(y = option_short, x = share, fill = option_short)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.2, show.legend = FALSE) +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  ggsci::scale_fill_npg() +
  scale_x_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    x = "Share of respondents obtaining the alternative as Rank 1",
    y = NULL,
    title = "TOPSIS top-ranked alternative by stakeholder type",
    subtitle = "Bars report the within-group share of respondents ranking each option first (Rank = 1)"
  ) +
  theme_readable +
  theme(panel.spacing = unit(1.0, "lines"))

print(pC)

ggsave(
  filename = file.path(dir_fig, "FIG_topsisC_rank1_share_by_stakeholder.png"),
  plot = pC,
  width = 16, height = 9.5, dpi = 320, bg = "white"
)

# --- 14) Plot D: Heatmap of stakeholder median TOPSIS scores ------------------
# This plot offers a compact "matrix view" of option scores by stakeholder type.
# It is useful when many facets become visually heavy, especially in the deliverable.
if (!all(is.na(topsis$score))) {
  
  med_scores <- topsis %>%
    group_by(stakeholder_type, option_short) %>%
    summarise(med_score = median(score, na.rm = TRUE), .groups = "drop")
  
  pD <- ggplot(med_scores, aes(x = option_short, y = stakeholder_type, fill = med_score)) +
    geom_tile(color = "white", linewidth = 0.35) +
    scale_fill_viridis(
      name = "Median\nscore",
      option = "viridis",
      direction = -1
    ) +
    labs(
      x = NULL,
      y = NULL,
      title = "Stakeholder-specific median TOPSIS scores",
      subtitle = "Tiles report median TOPSIS scores by stakeholder type and option"
    ) +
    theme_readable +
    theme(
      axis.text.x = element_text(size = 12),
      axis.text.y = element_text(size = 12)
    )
  
  print(pD)
  
  ggsave(
    filename = file.path(dir_fig, "FIG_topsisD_heatmap_median_scores.png"),
    plot = pD,
    width = 12.5, height = 7.5, dpi = 320, bg = "white"
  )
}

# --- 15) Plot E: Similarity across stakeholder types (Spearman on medians) ----
# Similarity is defined as Spearman correlation between stakeholder-specific
# vectors of option medians (based on TOPSIS scores). This captures whether
# groups "order" options similarly, independently of absolute scaling.
if (!all(is.na(topsis$score))) {
  
  profile <- topsis %>%
    group_by(stakeholder_type, option_short) %>%
    summarise(med = median(score, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = option_short, values_from = med)
  
  prof_mat <- profile %>%
    arrange(stakeholder_type) %>%
    column_to_rownames("stakeholder_type") %>%
    as.matrix()
  
  corr_mat <- suppressWarnings(cor(t(prof_mat), method = "spearman", use = "pairwise.complete.obs"))
  
  corr_df <- as.data.frame(as.table(corr_mat)) %>%
    rename(type_1 = Var1, type_2 = Var2, rho = Freq) %>%
    mutate(
      type_1 = factor(type_1, levels = rownames(corr_mat)),
      type_2 = factor(type_2, levels = rownames(corr_mat))
    )
  
  pE <- ggplot(corr_df, aes(x = type_1, y = type_2, fill = rho)) +
    geom_tile(color = "white", linewidth = 0.35) +
    scale_fill_viridis(
      name = "Spearman\nrho",
      option = "viridis",
      direction = -1,
      limits = c(-1, 1)
    ) +
    labs(
      x = NULL,
      y = NULL,
      title = "Similarity of TOPSIS option profiles across stakeholder types",
      subtitle = "Spearman correlation of stakeholder-specific option medians (TOPSIS scores)"
    ) +
    theme_readable +
    theme(
      axis.text.x = element_text(size = 12, angle = 35, hjust = 1),
      axis.text.y = element_text(size = 12)
    )
  
  print(pE)
  
  ggsave(
    filename = file.path(dir_fig, "FIG_topsisE_similarity_matrix_stakeholder_types.png"),
    plot = pE,
    width = 12, height = 9, dpi = 320, bg = "white"
  )
}

################################################################################
# End of script
################################################################################
