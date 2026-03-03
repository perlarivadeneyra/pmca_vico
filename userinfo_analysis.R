################################################################################
# Wordcloud (wordcloud2) -> PNG only
# Author: Sebastian Raimondo
# Created by Federico Cornacchia on 03/02/2026
#
# Folder structure assumed:
#   <project_root>/analisi/
#     ├─ CODES/   (this script lives here)
#     ├─ INPUT/   (your .txt inputs live here)
#     └─ OUTPUT/  (plots will be saved here)
#
# Output (base):
# - WORDCLOUD_CRITICAL.png
# - WORDCLOUD_PRIORITY.png
#
# Output (composite update):
# - WORDCLOUD_CRITICAL_update_COMPOSITE.png
# - WORDCLOUD_PRIORITY_update_COMPOSITE.png
################################################################################

rm(list = ls())

#### SETTINGS ####
top_n <- 300
seed  <- 2

#### RUN CONFIG (two pipelines, same logic) ####
runs <- list(
  CRITICAL = list(
    words_file   = "WORDS_CRITICAL.txt",
    nowords_file = "NO_WORDS_CRITICAL.txt",
    out_wc2_png  = "WORDCLOUD_CRITICAL.png"
  ),
  PRIORITY = list(
    words_file   = "WORDS_PRIORITY.txt",
    nowords_file = "NO_WORDS_PRIORITY.txt",
    out_wc2_png  = "WORDCLOUD_PRIORITY.png"
  )
)

#### DIRECTORIES ####
get_script_dir <- function() {
  # rstudioapi is optional; if missing or not in RStudio, return NA.
  if (!requireNamespace("rstudioapi", quietly = TRUE)) return(NA_character_)
  out <- tryCatch(
    dirname(rstudioapi::getActiveDocumentContext()$path),
    error = function(e) NA_character_
  )
  out
}

find_analisi_root <- function(start_dir) {
  d <- normalizePath(start_dir, winslash = "\\", mustWork = TRUE)
  
  for (i in 0:12) {
    input_ok  <- dir.exists(file.path(d, "INPUT"))
    output_ok <- dir.exists(file.path(d, "OUTPUT"))
    codes_ok  <- dir.exists(file.path(d, "CODES"))
    
    if (input_ok && output_ok && codes_ok) return(d)
    if (input_ok && output_ok) return(d)
    
    parent <- dirname(d)
    if (parent == d) break
    d <- parent
  }
  
  stop(
    "Could not locate the 'analisi' root folder.\n",
    "Start dir was: ", start_dir, "\n",
    "Expected a parent folder containing at least: INPUT/ and OUTPUT/ (and ideally CODES/).\n",
    "Fix: run the script from within analisi/CODES/, OR setwd('.../analisi') manually."
  )
}

script_dir <- get_script_dir()
start_dir  <- if (!is.na(script_dir) && nzchar(script_dir)) script_dir else getwd()

home <- find_analisi_root(start_dir)
setwd(home)

input.dir  <- file.path(home, "INPUT")
output.dir <- file.path(home, "OUTPUT")

if (!dir.exists(input.dir)) {
  stop("INPUT directory not found: ", input.dir,
       "\nExpected: <...>/analisi/INPUT")
}
if (!dir.exists(output.dir)) {
  dir.create(output.dir, recursive = TRUE)
}

#### LIBRARIES ####
options(repos = c(CRAN = "https://cloud.r-project.org"))

pkg_needed <- c(
  "tidyverse",
  "wordcloud2",
  "htmlwidgets",
  "webshot2",
  "chromote",
  "RColorBrewer",
  "viridis"
)

pkg_missing <- pkg_needed[!pkg_needed %in% rownames(installed.packages())]
if (length(pkg_missing) > 0) {
  message("📦 Installing missing packages: ", paste(pkg_missing, collapse = ", "))
  install.packages(pkg_missing, dependencies = TRUE)
}

library(tidyverse)
library(wordcloud2)
library(htmlwidgets)
library(webshot2)
library(chromote)
library(RColorBrewer)
library(viridis)

#### HELPERS ####
removeSpecial <- function(x) {
  x <- gsub("\\b\\S*\\d+\\S*\\b", " ", x)
  x <- gsub("[^a-zA-Z\\s]", " ", x)
  x
}

#### MAIN LOOP (CRITICAL + PRIORITY) ####
for (run_name in names(runs)) {
  
  message("\n==============================")
  message("▶ RUN: ", run_name)
  message("==============================")
  
  cfg <- runs[[run_name]]
  
  input.file   <- file.path(input.dir,  cfg$words_file)
  nowords.file <- file.path(input.dir,  cfg$nowords_file)
  png_out      <- file.path(output.dir, cfg$out_wc2_png)
  
  if (!file.exists(input.file))   stop("Missing file: ", input.file)
  if (!file.exists(nowords.file)) stop("Missing file: ", nowords.file)
  
  raw_lines <- readLines(input.file, warn = FALSE, encoding = "UTF-8")
  raw_text  <- paste(raw_lines, collapse = " ")
  
  nowords <- readLines(nowords.file, warn = FALSE, encoding = "UTF-8") %>%
    tolower() %>%
    trimws() %>%
    discard(~ .x == "" | startsWith(.x, "#")) %>%
    unique()
  
  clean_text <- raw_text %>%
    tolower() %>%
    removeSpecial() %>%
    gsub("\\s+", " ", ., perl = TRUE) %>%
    trimws()
  
  tokens <- unlist(strsplit(clean_text, "\\s+", perl = TRUE))
  tokens <- tokens[tokens != ""]
  
  df <- tibble(word = tokens) %>%
    count(word, name = "freq") %>%
    mutate(word = tolower(word)) %>%
    filter(freq > 0) %>%
    filter(!word %in% nowords) %>%
    arrange(desc(freq)) %>%
    slice_head(n = top_n)
  
  if (nrow(df) == 0) {
    stop("No terms remain after filtering for run: ", run_name,
         "\nCheck that NO_WORDS is not too aggressive.")
  }
  
  set.seed(seed)
  
  wc <- wordcloud2(
    data  = df,
    size  = 1,
    color = rev(rep_len(RColorBrewer::brewer.pal(9, "YlGnBu"), nrow(df))),
    shape = "circle",
    backgroundColor = "lightskyblue"
  )
  
  tmp_html <- file.path(tempdir(), paste0("wc_", run_name, "_", Sys.getpid(), ".html"))
  htmlwidgets::saveWidget(wc, tmp_html, selfcontained = TRUE)
  
  webshot2::webshot(
    url     = tmp_html,
    file    = png_out,
    vwidth  = 1000,
    vheight = 700,
    delay   = 1
  )
  
  unlink(tmp_html)
  message("Saved PNG: ", png_out)
}

###############################################################################
# ADD-ON: COMPOSITE PHRASES WORDCLOUD2 (UPDATE FILES) -> PNG only
###############################################################################

#### PHRASE LISTS (force composites) ####
phrases_critical <- c(
  "tourism related construction",
  "hazelnut cultivation",
  "Agricultural management",
  "lack town connections",
  "sediment input reduction",
  "water level",
  "climate change",
  "nutrient loading",
  "tourism related pollution",
  "fish and bird reduction",
  "hydraulic intervention needs",
  "poor management",
  "territorial control",
  "water quality",
  "hydrogeological instability",
  "few lake trails",
  "intensive agriculture",
  "territorial management",
  "water abstraction",
  "nutrient accumulation",
  "sewage systems",
  "anthropogenic impact",
  "pesticide pollution"
)

phrases_priority <- c(
  "buffer strip",
  "shore renaturalisation",
  "nature based experiences",
  "lake renaturalisation",
  "sustainable agriculture",
  "financial solutions",
  "stakeholder involvement",
  "ecological walkway",
  "containing erosion",
  "sustainable tourism",
  "cycle path",
  "water regulation",
  "water oxygenation",
  "organic matter input reduction",
  "collection basins",
  "rainwater runoff regulation",
  "agriculture treatment regulation and scheduling",
  "agricultural practices",
  "producer tourism meetings",
  "information exchange",
  "dry stone walls restoration",
  "nature based solutions",
  "limiting erosion",
  "pressure identification",
  "environmentally compatible phytosanitary treatments",
  "phytosanitary controls",
  "ground cover management",
  "vegetated buffer strips",
  "riparian vegetation",
  "lake access improvement",
  "natural agriculture",
  "health rights",
  "citizen information",
  "nature reserve"
)

#### HELPERS (local to this add-on) ####
make_phrase_pattern <- function(phrase) {
  parts <- unlist(strsplit(tolower(phrase), "\\s+"))
  paste0("\\b", paste(parts, collapse = "[\\s-]+"), "\\b")
}

apply_phrase_glue <- function(text, phrases) {
  out <- text
  for (ph in phrases) {
    ph_lc <- tolower(ph)                         # <-- normalise here (fixes "Agricultural ...")
    pat   <- make_phrase_pattern(ph_lc)
    token <- gsub("\\s+", "_", ph_lc)            # "foo bar" -> "foo_bar"
    out   <- stringr::str_replace_all(out, stringr::regex(pat, ignore_case = TRUE), token)
  }
  out
}

removeSpecial_keep_underscore <- function(x) {
  x <- gsub("\\b\\S*\\d+\\S*\\b", " ", x)
  x <- gsub("[^a-zA-Z_\\s-]", " ", x)
  x
}

build_wc2_png_from_update <- function(words_file, nowords_file, out_png, phrases, run_tag) {
  
  raw_lines <- readLines(words_file, warn = FALSE, encoding = "UTF-8")
  raw_text  <- paste(raw_lines, collapse = " ")
  
  nowords <- readLines(nowords_file, warn = FALSE, encoding = "UTF-8") %>%
    tolower() %>%
    trimws() %>%
    discard(~ .x == "" | startsWith(.x, "#")) %>%
    unique()
  
  glued_text <- apply_phrase_glue(raw_text, phrases)
  
  clean_text <- glued_text %>%
    tolower() %>%
    removeSpecial_keep_underscore() %>%
    gsub("[\\s-]+", " ", ., perl = TRUE) %>%
    trimws()
  
  tokens <- unlist(strsplit(clean_text, "\\s+", perl = TRUE))
  tokens <- tokens[tokens != ""]
  
  df <- tibble(word = tokens) %>%
    mutate(word = tolower(word)) %>%
    filter(nchar(word) >= 3) %>%
    count(word, name = "freq") %>%
    filter(freq > 0) %>%
    filter(!word %in% nowords) %>%
    arrange(desc(freq)) %>%
    slice_head(n = top_n)
  
  if (nrow(df) == 0) {
    stop("No terms remain after filtering for file: ", basename(words_file),
         "\nCheck NO_WORDS and/or the phrase list.")
  }
  
  df_plot <- df %>%
    mutate(word = gsub("_", " ", word))
  
  set.seed(seed)
  
  wc <- wordcloud2(
    data  = df_plot,
    size  = 1,
    color = viridis(nrow(df_plot), option = "D", direction = -1),
    shape = "circle",
    backgroundColor = "#ddeff5"
  )
  
  tmp_html <- file.path(
    tempdir(),
    paste0("wc_update_", run_tag, "_", Sys.getpid(), "_", sample.int(1e9, 1), ".html")
  )
  htmlwidgets::saveWidget(wc, tmp_html, selfcontained = TRUE)
  
  webshot2::webshot(
    url     = tmp_html,
    file    = out_png,
    vwidth  = 1000,
    vheight = 700,
    delay   = 1
  )
  
  unlink(tmp_html)
  message("Saved COMPOSITE PNG: ", out_png)
}

#### RUN (UPDATE FILES) ####
critical_update_file <- file.path(input.dir, "WORDS_CRITICAL_update.txt")
priority_update_file <- file.path(input.dir, "WORDS_PRIORITY_update.txt")

critical_nowords_file <- file.path(input.dir, "NO_WORDS_CRITICAL.txt")
priority_nowords_file <- file.path(input.dir, "NO_WORDS_PRIORITY.txt")

critical_out_png <- file.path(output.dir, "WORDCLOUD_CRITICAL_update_COMPOSITE.png")
priority_out_png <- file.path(output.dir, "WORDCLOUD_PRIORITY_update_COMPOSITE.png")

if (!file.exists(critical_update_file)) stop("Missing file: ", critical_update_file)
if (!file.exists(priority_update_file)) stop("Missing file: ", priority_update_file)
if (!file.exists(critical_nowords_file)) stop("Missing file: ", critical_nowords_file)
if (!file.exists(priority_nowords_file)) stop("Missing file: ", priority_nowords_file)

build_wc2_png_from_update(
  words_file   = critical_update_file,
  nowords_file = critical_nowords_file,
  out_png      = critical_out_png,
  phrases      = phrases_critical,
  run_tag      = "CRITICAL"
)

build_wc2_png_from_update(
  words_file   = priority_update_file,
  nowords_file = priority_nowords_file,
  out_png      = priority_out_png,
  phrases      = phrases_priority,
  run_tag      = "PRIORITY"
)
