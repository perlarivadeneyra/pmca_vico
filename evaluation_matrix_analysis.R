################################################################################
# PMCA (pDSS) — Evaluation matrix analysis from .mD5 files (completed only)
#
# Purpose
#   Extract evaluation-matrix scores (Likert 1–5) stored in individual .mD5 files,
#   merge them with respondent metadata (stakeholder type), and produce a set of
#   descriptive visual summaries for PMCA reporting.
#
# Focus
#   COMPLETED questionnaires only (n = 25), as documented in
#   users_modified_all_comments_english_status_completed.xlsx.
#
# Outputs (saved to OUTPUT/FIGURES/):
#   (A) Overall option comparison (respondent-level option means; median + IQR/2)
#   (B) Option comparison by stakeholder type (same statistic; faceted)
#   (C) Heatmap of stakeholder-specific median scores (criteria × options)
#   (D) Heatmap of within-group disagreement (IQR; criteria × options)
#   (E) High-endorsement share: respondent-level option mean ≥ 4
#   (F) Similarity matrix across stakeholder types (Spearman correlation of
#       option-median profiles)
#
# Key robustness note
#   The most common source of NA categories is inconsistency between mapped
#   English labels and factor level definitions. This script defines ONE canonical
#   English vocabulary and uses it consistently throughout.
#
# IMPORTANT UPDATE (label overlap + the "misaligned whisker" bug)
#   - We DO NOT abbreviate options by changing the underlying factor levels.
#   - All summaries are computed using the canonical full option names.
#   - Abbreviations are applied ONLY at plotting time via scale_x_discrete(labels=...),
#     preventing duplicated "Restoration"/"Restoration " categories and misaligned bars.
################################################################################

rm(list = ls())

# --- 1) Packages --------------------------------------------------------------
library(tidyverse)
library(readxl)
library(janitor)
library(ggsci)
library(viridis)
library(scales)

# --- 2) Plot style ------------------------------------------------------------
theme_set(theme_minimal(base_size = 16))

theme_readable <- theme(
  axis.title.x = element_text(size = 15, margin = margin(t = 10)),
  axis.title.y = element_text(size = 15, margin = margin(r = 10)),
  axis.text.x  = element_text(size = 13),
  axis.text.y  = element_text(size = 13),
  plot.title    = element_text(size = 20, face = "bold"),
  plot.subtitle = element_text(size = 14, margin = margin(b = 10)),
  plot.caption  = element_text(size = 11, margin = margin(t = 10), colour = "grey25"),
  panel.grid.minor = element_blank(),
  strip.text = element_text(size = 14, face = "bold", colour = "grey15"),
  legend.title = element_text(size = 13),
  legend.text  = element_text(size = 12),
  plot.title.position = "plot",
  plot.margin = margin(t = 10, r = 10, b = 20, l = 10)
)

# --- 3) Directories -----------------------------------------------------------
getwd()
dir_input  <- "INPUT"
dir_output <- "OUTPUT"
dir_fig    <- file.path(dir_output, "FIGURES")

if (!dir.exists(dir_output)) dir.create(dir_output, recursive = TRUE)
if (!dir.exists(dir_fig))    dir.create(dir_fig, recursive = TRUE)

# --- 4) Inputs ----------------------------------------------------------------
users_file <- file.path(dir_input, "users_modified_all_comments_english_status_completed.xlsx")
md5_files  <- list.files(dir_input, pattern = "\\.mD5$", full.names = TRUE)

if (length(md5_files) == 0) stop("No .mD5 files found in INPUT/. Check file names and paths.")

# --- 5) Users metadata --------------------------------------------------------
users <- read_excel(users_file) %>%
  clean_names() %>%
  transmute(
    id = as.integer(id),
    stakeholder_type = as.character(stakeholder_type_wrt)
  ) %>%
  mutate(stakeholder_type = stringr::str_squish(stakeholder_type))

stopifnot(nrow(users) == 25)

# --- 6) ID from filename ------------------------------------------------------
extract_id_from_md5_filename <- function(path) {
  fname  <- basename(path)
  id_str <- stringr::str_match(fname, "\\((\\d+)\\)\\.mD5$")[, 2]
  if (is.na(id_str)) stop(paste0("Cannot extract ID from filename: ", fname))
  as.integer(id_str)
}

# --- 7) Parse INDICATOR VALUES ------------------------------------------------
parse_md5_indicator_values <- function(path) {
  
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  
  i0 <- which(stringr::str_detect(x, "^INDICATOR VALUES\\s*$"))
  if (length(i0) == 0) stop(paste0("No 'INDICATOR VALUES' section found in: ", basename(path)))
  i0 <- i0[1]
  
  i_header <- i0 + 1
  while (i_header <= length(x) && stringr::str_trim(x[i_header]) == "") i_header <- i_header + 1
  if (i_header > length(x)) stop(paste0("Header line missing after 'INDICATOR VALUES' in: ", basename(path)))
  
  header_line <- x[i_header]
  
  header_parts <- stringr::str_split(header_line, "\\s*>\\s*", simplify = TRUE) %>%
    as.character() %>%
    stringr::str_squish()
  
  if (length(header_parts) < 3) stop(paste0("Unexpected header structure in: ", basename(path)))
  
  option_raw <- header_parts[3:length(header_parts)]
  
  i1 <- i_header + 1
  i_end <- which(stringr::str_detect(x, "^VALUE FUNCTION\\s*$"))
  if (length(i_end) == 0) i_end <- length(x) else i_end <- i_end[1] - 1
  
  section_lines <- x[i1:i_end]
  section_lines <- section_lines[stringr::str_trim(section_lines) != ""]
  section_lines <- section_lines[stringr::str_detect(section_lines, ">")]
  
  if (length(section_lines) == 0) {
    return(tibble(criterion_raw = character(), option_raw = character(), score = numeric()))
  }
  
  purrr::map_dfr(section_lines, function(line) {
    parts <- stringr::str_split(line, "\\s*>\\s*", simplify = TRUE) %>%
      as.character() %>%
      stringr::str_squish()
    
    crit <- parts[1]
    vals <- parts[3:length(parts)]
    vals_num <- suppressWarnings(as.numeric(vals))
    
    if (length(vals_num) != length(option_raw)) {
      stop(
        paste0(
          "Score count does not match option count in ", basename(path),
          ". Options: ", length(option_raw),
          ", Scores: ", length(vals_num),
          ". Problem line: ", line
        )
      )
    }
    
    tibble(
      criterion_raw = crit,
      option_raw    = option_raw,
      score         = vals_num
    )
  })
}

# --- 8) Read + merge all .mD5 -------------------------------------------------
eval_long_raw <- purrr::map_dfr(md5_files, function(f) {
  tibble(
    id = extract_id_from_md5_filename(f),
    file_name = basename(f)
  ) %>%
    bind_cols(parse_md5_indicator_values(f))
}) %>%
  inner_join(users, by = "id")

missing_ids <- setdiff(users$id, unique(eval_long_raw$id))
if (length(missing_ids) > 0) {
  warning(
    paste0(
      "Some completed IDs have no parsed .mD5 scores and were dropped: ",
      paste(missing_ids, collapse = ", "),
      ". Check whether the corresponding .mD5 files exist and contain 'INDICATOR VALUES'."
    )
  )
}

# --- 9) Strict label mapping --------------------------------------------------
criterion_map <- c(
  "Naturali"       = "Natural",
  "Sociali"        = "Social",
  "Finanziari"     = "Financial",
  "di Ispirazione" = "Inspirational",
  "Ispirazione"    = "Inspirational"
)

option_map <- c(
  "Gestione attuale" = "Current management (BAU)",
  "Ottimizzazione dell inerbimento nei noccioleti" = "Grassing optimisation in hazelnut groves",
  "Azioni di conservazione e ripristino ambientale" = "Environmental conservation and restoration actions",
  "Passeggiata naturalistica" = "Nature trail"
)

# HARD sanitiser: remove NBSP + squish
sanitize_text <- function(x) {
  x %>%
    stringr::str_replace_all("\u00A0", " ") %>%  # NBSP -> space
    stringr::str_squish()
}

eval_long <- eval_long_raw %>%
  mutate(
    criterion_raw = sanitize_text(criterion_raw),
    option_raw    = sanitize_text(option_raw),
    criterion = recode(criterion_raw, !!!criterion_map, .default = NA_character_),
    option    = recode(option_raw,    !!!option_map,    .default = NA_character_),
    # sanitize again AFTER recode (paranoia: protects from trailing spaces in map values)
    criterion = sanitize_text(criterion),
    option    = sanitize_text(option)
  )

if (any(is.na(eval_long$criterion))) {
  bad <- eval_long %>% filter(is.na(criterion)) %>% distinct(criterion_raw) %>% pull(criterion_raw)
  stop(paste0("Unmapped criterion labels detected: ", paste(bad, collapse = " | ")))
}
if (any(is.na(eval_long$option))) {
  bad <- eval_long %>% filter(is.na(option)) %>% distinct(option_raw) %>% pull(option_raw)
  stop(paste0("Unmapped option labels detected: ", paste(bad, collapse = " | ")))
}

criterion_levels <- c("Natural", "Social", "Financial", "Inspirational")

option_levels <- c(
  "Current management (BAU)",
  "Grassing optimisation in hazelnut groves",
  "Environmental conservation and restoration actions",
  "Nature trail"
)

eval_long <- eval_long %>%
  mutate(
    stakeholder_type = factor(stakeholder_type),
    criterion = factor(criterion, levels = criterion_levels),
    option    = factor(option, levels = option_levels),
    score     = as.numeric(score)
  ) %>%
  filter(!is.na(score))

# --- 9b) Abbreviations (ONLY for plotting) -----------------------------------
option_short <- c(
  "Current management (BAU)" = "BAU",
  "Grassing optimisation in hazelnut groves" = "Grassing opt.",
  "Environmental conservation and restoration actions" = "Restoration",
  "Nature trail" = "Nature trail"
)

abbr_caption <- paste0(
  "Abbreviations: BAU = Current management (BAU); ",
  "Grassing opt. = Grassing optimisation in hazelnut groves; ",
  "Restoration = Environmental conservation and restoration actions; ",
  "Nature trail = Nature trail."
)

# --- 10) Integrity checks -----------------------------------------------------
chk_cells <- eval_long %>% count(id, name = "n_cells")
if (any(chk_cells$n_cells != 16)) {
  bad <- chk_cells %>% filter(n_cells != 16)
  warning(
    paste0(
      "Some respondents do not have 16 evaluation-matrix scores (4×4). IDs: ",
      paste(bad$id, collapse = ", "),
      ". This can reflect missing entries in pDSS."
    )
  )
}

# --- 11) Respondent-level option means ----------------------------------------
opt_mean_by_id <- eval_long %>%
  group_by(id, stakeholder_type, option) %>%
  summarise(mean_score = mean(score, na.rm = TRUE), .groups = "drop")

# --- 12) Plot A: Overall option comparison -----------------------------------
opt_overall_sum <- opt_mean_by_id %>%
  group_by(option) %>%
  summarise(
    med  = median(mean_score, na.rm = TRUE),
    q25  = quantile(mean_score, 0.25, na.rm = TRUE),
    q75  = quantile(mean_score, 0.75, na.rm = TRUE),
    iqr  = q75 - q25,
    ymin = med - iqr / 2,
    ymax = med + iqr / 2,
    .groups = "drop"
  )

# same position for point + errorbar (defensive)
pd <- position_dodge(width = 0.55)

p_opt_overall <- ggplot(opt_overall_sum, aes(x = option, y = med, colour = option, group = option)) +
  geom_point(size = 3.8, shape = 16, position = pd, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ymin, ymax = ymax), width = 0.14, linewidth = 0.9,
                position = pd, show.legend = FALSE) +
  ggsci::scale_color_npg() +
  scale_y_continuous(limits = c(1, 5), breaks = 1:5) +
  scale_x_discrete(labels = option_short, drop = FALSE) +
  labs(
    x = NULL,
    y = "Median Likert score (overall)",
    title = "Option comparison from the evaluation matrix",
    subtitle = "Points show overall medians; whiskers indicate approximate dispersion (IQR/2)",
    caption = abbr_caption
  ) +
  theme_readable +
  theme(axis.text.x = element_text(size = 12, angle = 35, hjust = 1, vjust = 1))

print(p_opt_overall)

ggsave(
  filename = file.path(dir_fig, "FIG_evalA_option_comparison_overall.png"),
  plot = p_opt_overall,
  width = 12.5, height = 6.5, dpi = 320, bg = "white"
)

# --- 13) Plot B: Option comparison by stakeholder type ------------------------
opt_by_type_sum <- opt_mean_by_id %>%
  group_by(stakeholder_type, option) %>%
  summarise(
    med  = median(mean_score, na.rm = TRUE),
    q25  = quantile(mean_score, 0.25, na.rm = TRUE),
    q75  = quantile(mean_score, 0.75, na.rm = TRUE),
    iqr  = q75 - q25,
    ymin = med - iqr / 2,
    ymax = med + iqr / 2,
    .groups = "drop"
  ) %>%
  mutate(option = factor(as.character(option), levels = option_levels)) # re-enforce levels

# BLOCKING CHECK: if duplicates exist, STOP and show them (this catches "phantom" options)
dups <- opt_by_type_sum %>%
  count(stakeholder_type, option) %>%
  filter(n > 1)

if (nrow(dups) > 0) {
  print(dups)
  stop("Duplicate rows detected in opt_by_type_sum (stakeholder_type × option). Fix labels upstream.")
}

p_opt_by_type <- ggplot(opt_by_type_sum, aes(x = option, y = med, colour = option, group = option)) +
  geom_point(size = 3.2, shape = 16, position = pd, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ymin, ymax = ymax), width = 0.14, linewidth = 0.85,
                position = pd, show.legend = FALSE) +
  ggsci::scale_color_npg() +
  scale_y_continuous(limits = c(1, 5), breaks = 1:5) +
  scale_x_discrete(labels = option_short, drop = FALSE) +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  labs(
    x = NULL,
    y = "Median Likert score",
    title = "Option comparison by stakeholder type",
    subtitle = "Medians are computed from respondent-level option means (mean across criteria)",
    caption = abbr_caption
  ) +
  theme_readable +
  theme(
    axis.text.x = element_text(size = 12, angle = 35, hjust = 1, vjust = 1),
    panel.spacing = unit(1.0, "lines")
  )

print(p_opt_by_type)

ggsave(
  filename = file.path(dir_fig, "FIG_evalB_option_comparison_by_stakeholder.png"),
  plot = p_opt_by_type,
  width = 16, height = 9.5, dpi = 320, bg = "white"
)

# --- 14) Plot C: Heatmap of stakeholder-specific median scores ----------------
heat_med <- eval_long %>%
  group_by(stakeholder_type, criterion, option) %>%
  summarise(med_score = median(score, na.rm = TRUE), .groups = "drop")

p_heat_med <- ggplot(heat_med, aes(x = option, y = criterion, fill = med_score)) +
  geom_tile(color = "white", linewidth = 0.35) +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  scale_fill_viridis(
    name = "Median\nscore",
    option = "viridis",
    direction = -1,
    limits = c(1, 5),
    breaks = 1:5
  ) +
  scale_x_discrete(labels = option_short, drop = FALSE) +
  labs(
    x = NULL, y = NULL,
    title = "Evaluation matrix summary by stakeholder type",
    subtitle = "Heatmaps report stakeholder-specific median Likert scores (criteria × options)",
    caption = abbr_caption
  ) +
  theme_readable +
  theme(
    axis.text.x = element_text(size = 11, angle = 35, hjust = 1, vjust = 1),
    axis.text.y = element_text(size = 12),
    legend.position = "right"
  )

print(p_heat_med)

ggsave(
  filename = file.path(dir_fig, "FIG_evalC_heatmap_median_scores_by_stakeholder.png"),
  plot = p_heat_med,
  width = 16, height = 10, dpi = 320, bg = "white"
)

# --- 15) Plot D: Heatmap of within-group disagreement (IQR) -------------------
heat_iqr <- eval_long %>%
  group_by(stakeholder_type, criterion, option) %>%
  summarise(iqr_score = IQR(score, na.rm = TRUE), .groups = "drop")

p_heat_iqr <- ggplot(heat_iqr, aes(x = option, y = criterion, fill = iqr_score)) +
  geom_tile(color = "white", linewidth = 0.35) +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  scale_fill_viridis(
    name = "IQR\n(score)",
    option = "magma",
    direction = -1
  ) +
  scale_x_discrete(labels = option_short, drop = FALSE) +
  labs(
    x = NULL, y = NULL,
    title = "Within-group disagreement in evaluation-matrix scores",
    subtitle = "Heatmaps report IQR (criteria × options) within each stakeholder type",
    caption = abbr_caption
  ) +
  theme_readable +
  theme(
    axis.text.x = element_text(size = 11, angle = 35, hjust = 1, vjust = 1),
    axis.text.y = element_text(size = 12),
    legend.position = "right"
  )

print(p_heat_iqr)

ggsave(
  filename = file.path(dir_fig, "FIG_evalD_heatmap_disagreement_IQR_by_stakeholder.png"),
  plot = p_heat_iqr,
  width = 16, height = 10, dpi = 320, bg = "white"
)

# --- 16) Plot E: High endorsement shares -------------------------------------
opt_high <- opt_mean_by_id %>%
  mutate(high_endorse = mean_score >= 4)

high_share <- opt_high %>%
  group_by(stakeholder_type, option) %>%
  summarise(
    n = n(),
    share_high = mean(high_endorse, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(option = factor(as.character(option), levels = option_levels))

p_high_share <- ggplot(high_share, aes(x = option, y = share_high, fill = option)) +
  geom_col(width = 0.78, colour = "white", linewidth = 0.2, na.rm = TRUE, show.legend = FALSE) +
  facet_wrap(~ stakeholder_type, ncol = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_x_discrete(labels = option_short, drop = FALSE) +
  ggsci::scale_fill_npg() +
  labs(
    x = NULL,
    y = "Share of respondents (mean ≥ 4)",
    title = "Overlap in strong option support by stakeholder type",
    subtitle = "Bars report the share of respondents with respondent-level option mean ≥ 4",
    caption = abbr_caption
  ) +
  theme_readable +
  theme(
    axis.text.x = element_text(size = 12, angle = 35, hjust = 1, vjust = 1),
    panel.spacing = unit(1.0, "lines")
  )

print(p_high_share)

ggsave(
  filename = file.path(dir_fig, "FIG_evalE_high_endorsement_share_by_stakeholder.png"),
  plot = p_high_share,
  width = 16, height = 9.8, dpi = 320, bg = "white"
)

# --- 17) Plot F: Similarity matrix across stakeholder types -------------------
profile_med <- opt_mean_by_id %>%
  group_by(stakeholder_type, option) %>%
  summarise(med = median(mean_score, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = option, values_from = med)

prof_mat <- profile_med %>%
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

p_similarity <- ggplot(corr_df, aes(x = type_1, y = type_2, fill = rho)) +
  geom_tile(color = "white", linewidth = 0.35) +
  scale_fill_viridis(
    name = "Spearman\nrho",
    option = "viridis",
    direction = -1,
    limits = c(-1, 1)
  ) +
  labs(
    x = NULL, y = NULL,
    title = "Similarity of option-evaluation profiles across stakeholder types",
    subtitle = "Spearman correlation of stakeholder-specific option medians (respondent-level means)"
  ) +
  theme_readable +
  theme(
    axis.text.x = element_text(size = 12, angle = 35, hjust = 1),
    axis.text.y = element_text(size = 12),
    legend.position = "right"
  )

print(p_similarity)

ggsave(
  filename = file.path(dir_fig, "FIG_evalF_similarity_matrix_stakeholder_types.png"),
  plot = p_similarity,
  width = 12, height = 9, dpi = 320, bg = "white"
)

################################################################################
# End of script
################################################################################

