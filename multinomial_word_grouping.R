#########################################################################################
# Project: Group separation and prediction from closed token list
# Goal: (1) Estimate group token distributions theta_g, (2) test separation via JSD,
#       (3) compute single-token posteriors P(g|w), confidence, entropy, KLD,
#       (4) optional person-level prediction via Multinomial Naive Bayes with LOOCV.
#
# INPUT (choose one format, CSV):
#   A) Long format with columns: person_id, group, token, n
#      - n is integer count of token occurrences for that person
#   B) Wide format with columns: person_id, group, <token_1>, <token_2>, ..., <token_V>
#      - token columns are integer counts
#
# NOTE (your current dataset layout):
#   - person_id column is: id_persona
#   - group column is: stakeholder_type
#   - tokens are provided at multiple combination levels, one column per level:
#       parole_singole, token_composto_2, token_composto_3, token_composto_4plus
#   - each of these columns contains one or more tokens separated by ';'
#
# OUTPUT (written to output.dir):
#   - theta_hat_long_<level>.csv            group-token posterior mean estimates (Dirichlet)
#   - jsd_permutation_test_<level>.csv      observed JSD statistic, null distribution, p-value
#   - token_posteriors_metrics_<level>.csv  P(g|w) + predicted group + confidence + entropy + KLD
#   - topk_tokens_by_group_<level>.csv      top-k tokens per predicted group
#   - loocv_person_prediction_<level>.csv   (optional) per-person predictions + metrics
#   - plots: heatmap, top-k bars, JSD null histogram, etc. (one subfolder per level)
#
#
# Author: Sebastian Alessandro Raimondo
# Creation  date: 14-Feb-2026
# Update    date: 16-Feb-2026

#########################################################################################

rm(list = ls())                                                                             # start with a clean environment

#### LIBRARIES ####
library(tidyverse)                                                                          # data wrangling + plotting

#### DIRECTORIES ####
home <- dirname(rstudioapi::getActiveDocumentContext()$path)                                # get script directory (RStudio)
setwd(home)                                                                                 # set working directory to script folder
input.dir <- file.path(home, '../INPUT/WP1_words_grouping')                                 # input folder
run_tag <- "PRIORITY"   # or "CRITICAL"
output.dir <- file.path(home, "../OUTPUT", paste0("words_group_analysis_", run_tag))
plot.dir   <- file.path(output.dir, "FIGURES")


dir.create(input.dir,  recursive = TRUE, showWarnings = FALSE)                              # create INPUT if missing
dir.create(output.dir, recursive = TRUE, showWarnings = FALSE)                              # create OUTPUT subtree if missing
dir.create(plot.dir,   recursive = TRUE, showWarnings = FALSE)                              # create PLOTS if missing

input_path <- file.path(input.dir, "WORDS_PRIORITY_FC.csv")                                    # input CSV (current layout)
#input_path <- file.path(input.dir, "WORDS_CRITICAL_FC.csv")                                    # input CSV (current layout)

#### INPUTS ####
alpha      <- 0.05                                                                          # Dirichlet smoothing per token (uniform prior)
prior_mode <- "uniform"                                                                     # "uniform" or "empirical" prior over groups
n_perm     <- 2000                                                                          # permutations for JSD separation test
seed       <- 1                                                                             # reproducibility seed
top_k      <- 15                                                                            # top-k tokens per group to show
do_loocv   <- TRUE                                                                          # run leave-one-person-out person-level prediction

#### HELPERS ####
safe_log <- function(x, eps = 1e-15) {                                                      # safe log to avoid -Inf
  log(pmax(x, eps))                                                                         # clamp values then log
}                                                                                           # end function

jsd_vec <- function(p, q, eps = 1e-15) {                                                    # Jensen-Shannon divergence (natural log)
  p <- pmax(p, eps)                                                                         # clamp p away from zero
  q <- pmax(q, eps)                                                                         # clamp q away from zero
  p <- p / sum(p)                                                                           # renormalize p to sum to 1
  q <- q / sum(q)                                                                           # renormalize q to sum to 1
  m <- 0.5 * (p + q)                                                                        # mixture distribution
  kl_pm <- sum(p * safe_log(p / m, eps = eps))                                              # KL(p||m)
  kl_qm <- sum(q * safe_log(q / m, eps = eps))                                              # KL(q||m)
  0.5 * kl_pm + 0.5 * kl_qm                                                                 # JSD(p,q)
}                                                                                           # end function

pairwise_jsd_stat <- function(theta_mat) {                                                  # summary separation statistic from theta matrix
  G <- nrow(theta_mat)                                                                      # number of groups
  jsd_vals <- c()                                                                           # collect pairwise JSD values
  for (i in 1:(G - 1)) {                                                                    # loop first index
    for (j in (i + 1):G) {                                                                  # loop second index
      jsd_vals <- c(jsd_vals, jsd_vec(theta_mat[i, ], theta_mat[j, ]))                      # append JSD(theta_i, theta_j)
    }                                                                                       # end inner loop
  }                                                                                         # end outer loop
  mean(jsd_vals)                                                                            # return mean pairwise JSD as a single statistic
}                                                                                           # end function

macro_f1 <- function(y_true, y_pred, labels) {                                              # macro-F1 for multiclass
  f1_each <- map_dbl(labels, function(lab) {                                                # compute F1 for each label
    tp <- sum(y_true == lab & y_pred == lab)                                                # true positives for this label
    fp <- sum(y_true != lab & y_pred == lab)                                                # false positives for this label
    fn <- sum(y_true == lab & y_pred != lab)                                                # false negatives for this label
    prec <- ifelse(tp + fp == 0, 0, tp / (tp + fp))                                         # precision (guard division by zero)
    rec  <- ifelse(tp + fn == 0, 0, tp / (tp + fn))                                         # recall (guard division by zero)
    ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))                               # F1 (guard zero)
  })                                                                                        # end map
  mean(f1_each)                                                                             # macro average
}                                                                                           # end function

tokenize_cell <- function(x) {                                                              # split a cell into tokens (keeps multi-word tokens)
  if (is.na(x)) return(character(0))                                                        # return empty if NA
  x2 <- str_trim(as.character(x))                                                           # trim whitespace
  if (!nzchar(x2)) return(character(0))                                                     # return empty if blank
  toks <- str_split(x2, pattern = "\\s*;\\s*", simplify = FALSE)[[1]]                       # split by ';' with flexible whitespace
  toks <- str_trim(toks)                                                                    # trim each token
  toks <- toks[nzchar(toks)]                                                                # drop empty tokens
  toks                                                                                      # return token vector
}                                                                                           # end function

run_level_analysis <- function(dt_long, level_tag, plot.dir, output.dir, alpha, prior_mode, n_perm, seed, top_k, do_loocv) {  # run full pipeline per level
  
  #### BUILD DOC-TERM MATRIX (X) ####
  vocab <- dt_long %>%                                                                        # start from long table
    distinct(token) %>%                                                                       # unique tokens
    arrange(token) %>%                                                                        # stable order
    pull(token)                                                                               # vector of tokens
  
  labels <- dt_long %>%                                                                       # start from long table
    distinct(group) %>%                                                                       # unique groups
    arrange(group) %>%                                                                        # stable order
    pull(group)                                                                               # vector of group labels
  
  X_wide <- dt_long %>%                                                                       # start from long table
    group_by(person_id, group, token) %>%                                                     # group to sum duplicates
    summarise(n = sum(n), .groups = "drop") %>%                                                # sum counts (safety)
    pivot_wider(names_from = token, values_from = n, values_fill = 0) %>%                     # doc-term matrix in wide form
    arrange(group, person_id)                                                                 # stable ordering
  
  person_ids <- X_wide$person_id                                                              # person ids in the matrix
  y_true     <- X_wide$group                                                                  # true group per person
  X_mat      <- as.matrix(X_wide %>% select(all_of(vocab)))                                   # numeric matrix (n_people x V)
  
  stopifnot(all(rowSums(X_mat) >= 0))                                                         # sanity check
  stopifnot(length(unique(person_ids)) == nrow(X_mat))                                        # ensure unique persons
  
  #### ESTIMATE THETA_g WITH UNIFORM DIRICHLET SMOOTHING ####
  group_counts_mat <- rowsum(X_mat, group = y_true, reorder = FALSE)                          # aggregate counts by group (G x V)
  Ng_vec           <- rowSums(group_counts_mat)                                                # total tokens per group (length G)
  theta_hat_mat    <- (group_counts_mat + alpha) / (Ng_vec + alpha * length(vocab))           # posterior mean theta_hat (G x V)
  
  theta_hat_long <- as_tibble(theta_hat_mat, rownames = "group") %>%                          # convert to long-friendly table
    pivot_longer(cols = all_of(vocab), names_to = "token", values_to = "theta_hat") %>%       # long format
    arrange(group, token)                                                                     # ordering
  
  readr::write_csv(theta_hat_long, file.path(output.dir, paste0("theta_hat_long_", level_tag, ".csv")))  # save theta estimates
  
  level_plot_dir <- file.path(plot.dir, level_tag)                                            # per-level plot folder
  dir.create(level_plot_dir, recursive = TRUE, showWarnings = FALSE)                          # create per-level plot folder
  
  #### PAIRWISE GROUP DISTANCES + PAIRWISE PERMUTATION TESTS (JSD) ####
  jsd_mat <- matrix(NA_real_, nrow = length(labels), ncol = length(labels),                   # allocate G x G JSD matrix
                    dimnames = list(labels, labels))                                          # set row/col names
  
  for (i in 1:length(labels)) {                                                               # loop row groups
    for (j in 1:length(labels)) {                                                             # loop col groups
      if (i == j) jsd_mat[i, j] <- 0                                                          # diagonal is zero
      if (i < j) jsd_mat[i, j] <- jsd_vec(theta_hat_mat[labels[i], ], theta_hat_mat[labels[j], ])  # compute upper triangle
      if (i > j) jsd_mat[i, j] <- jsd_mat[j, i]                                               # mirror to lower triangle
    }                                                                                         # end inner loop
  }                                                                                           # end outer loop
  
  jsd_mat_long <- as_tibble(jsd_mat, rownames = "g1") %>%                                     # convert matrix to tibble
    pivot_longer(cols = all_of(labels), names_to = "g2", values_to = "jsd") %>%               # long format
    mutate(g1 = as.character(g1), g2 = as.character(g2))                                      # enforce character
  
  readr::write_csv(jsd_mat_long, file.path(output.dir, paste0("jsd_group_matrix_", level_tag, ".csv")))  # save long matrix
  
  pair_tbl <- expand_grid(g1 = labels, g2 = labels) %>%                                       # all ordered pairs
    filter(g1 < g2)                                                                           # keep unique unordered pairs only
  
  pair_tbl <- pair_tbl %>%                                                                    # start from pair list
    mutate(                                                                                   # compute observed JSD per pair
      jsd_obs = map2_dbl(g1, g2, ~ jsd_vec(theta_hat_mat[.x, ], theta_hat_mat[.y, ]))         # observed pairwise JSD
    )                                                                                         # end mutate
  
  pair_perm_test <- function(g1, g2, X_mat, y_true, vocab, alpha, n_perm, seed) {             # permutation test for one pair
    set.seed(seed)                                                                            # set seed for reproducibility
    idx <- which(y_true %in% c(g1, g2))                                                       # restrict to persons in the two groups
    X_sub <- X_mat[idx, , drop = FALSE]                                                       # subset matrix
    y_sub <- y_true[idx]                                                                      # subset labels
    y_fac <- factor(y_sub, levels = c(g1, g2))                                                # force exactly two levels
    
    gc_obs <- rowsum(X_sub, group = y_fac, reorder = FALSE)                                   # observed group counts (2 x V)
    Ng_obs <- rowSums(gc_obs)                                                                 # observed totals
    th_obs <- (gc_obs + alpha) / (Ng_obs + alpha * length(vocab))                             # observed theta (2 x V)
    jsd_obs <- jsd_vec(th_obs[g1, ], th_obs[g2, ])                                            # observed JSD for the pair
    
    jsd_perm <- map_dbl(1:n_perm, function(b) {                                               # permutation loop
      y_p <- sample(y_fac, size = length(y_fac), replace = FALSE)                             # permute labels within the pair subset
      gc_p <- rowsum(X_sub, group = y_p, reorder = FALSE)                                     # permuted group counts
      Ng_p <- rowSums(gc_p)                                                                   # permuted totals
      th_p <- (gc_p + alpha) / (Ng_p + alpha * length(vocab))                                 # permuted theta
      jsd_vec(th_p[g1, ], th_p[g2, ])                                                         # permuted JSD
    })                                                                                        # end permutation loop
    
    p_val <- (1 + sum(jsd_perm >= jsd_obs)) / (n_perm + 1)                                    # right-tail p-value with +1 rule
    tibble(p_raw = p_val)                                                                     # return tibble row
  }                                                                                           # end function
  
  pair_res <- pair_tbl %>%                                                                    # start from pair table
    mutate(                                                                                   # run permutation test per pair
      out = pmap(list(g1, g2), ~ pair_perm_test(..1, ..2, X_mat, y_true, vocab, alpha, n_perm, seed))
    ) %>%                                                                                     # end mutate
    unnest(out) %>%                                                                           # expand results
    mutate(p_fdr = p.adjust(p_raw, method = "BH")) %>%                                        # FDR correction across pairs
    mutate(sig = p_fdr < 0.05)                                                                # significance flag at 0.05
  
  readr::write_csv(pair_res, file.path(output.dir, paste0("jsd_pairwise_tests_", level_tag, ".csv")))    # save pairwise tests
  
  sig_long <- pair_res %>%                                                                    # make long significance table for annotation
    transmute(g1, g2, sig) %>%                                                                # keep only significance
    bind_rows(pair_res %>% transmute(g1 = g2, g2 = g1, sig))                                  # mirror to both triangles
  
  jsd_annot <- jsd_mat_long %>%                                                               # start from JSD long
    left_join(sig_long, by = c("g1", "g2")) %>%                                               # attach significance (NA on diagonal)
    mutate(sig = ifelse(is.na(sig), FALSE, sig))                                              # set diagonal NA to FALSE
  
  p_jsd_heat_sig <- ggplot(jsd_annot, aes(x = g2, y = g1, fill = jsd)) +                      # heatmap with JSD values
    geom_tile() +                                                                              # tiles
    geom_text(aes(label = ifelse(sig & g1 != g2, "*", "")), size = 6) +                       # star where pair is significant
    labs(                                                                                     # labels
      title    = paste0("Group distances (JSD) with pairwise significance (", level_tag, ")"),# title
      subtitle = "Fill = JSD(theta_g, theta_h). '*' indicates BH-FDR p < 0.05 (pairwise permutation test).",
      x        = "Group",                                                                     # x label
      y        = "Group",                                                                     # y label
      fill     = "JSD"                                                                        # legend
    ) +                                                                                       # end labs
    theme_minimal()                                                                           # theme
  
  ggsave(file.path(level_plot_dir, paste0("plot_jsd_group_matrix_sig_", level_tag, ".png")),  # save plot
         p_jsd_heat_sig, width = 7, height = 6, dpi = 200)                                    # size
  
  #### GROUP SEPARATION TEST VIA JSD (PERMUTATION) ####
  set.seed(seed)                                                                              # set seed for reproducibility (perm test)
  jsd_obs <- pairwise_jsd_stat(theta_hat_mat)                                                  # observed separation statistic
  
  perm_stats <- map_dbl(1:n_perm, function(b) {                                                # permutation loop
    y_perm <- sample(y_true, size = length(y_true), replace = FALSE)                           # permute group labels across persons
    gc_perm <- rowsum(X_mat, group = y_perm, reorder = FALSE)                                  # aggregate counts under permutation
    Ng_perm <- rowSums(gc_perm)                                                                # totals under permutation
    th_perm <- (gc_perm + alpha) / (Ng_perm + alpha * length(vocab))                           # theta_hat under permutation
    pairwise_jsd_stat(th_perm)                                                                 # separation statistic under permutation
  })                                                                                           # end permutation
  
  p_val <- (1 + sum(perm_stats >= jsd_obs)) / (n_perm + 1)                                     # permutation p-value (right tail, with +1 rule)
  
  jsd_test_tbl <- tibble(                                                                      # collect test results
    level         = level_tag,                                                                 # level tag
    stat_observed = jsd_obs,                                                                   # observed statistic
    p_value       = p_val,                                                                     # permutation p-value
    n_perm        = n_perm,                                                                    # number of permutations
    alpha         = alpha,                                                                     # smoothing used
    prior_mode    = prior_mode                                                                 # prior choice for later steps
  )                                                                                           # end tibble
  
  readr::write_csv(jsd_test_tbl, file.path(output.dir, paste0("jsd_permutation_test_", level_tag, ".csv")))     # save summary table
  readr::write_csv(tibble(jsd_stat = perm_stats), file.path(output.dir, paste0("jsd_null_distribution_", level_tag, ".csv")))  # save null
  
  p_jsd_null <- ggplot(tibble(jsd_stat = perm_stats), aes(x = jsd_stat)) +                    # start plot
    geom_histogram(bins = 40) +                                                               # histogram of null stats
    geom_vline(xintercept = jsd_obs, linetype = "dashed") +                                   # observed line
    labs(                                                                                     # labels
      title    = paste0("Permutation test for group separation (", level_tag, ")"),           # title
      subtitle = paste0("Observed mean pairwise JSD = ", round(jsd_obs, 4),                    # subtitle part 1
                        " | p-value = ", signif(p_val, 3)),                                   # subtitle part 2
      x        = "Mean pairwise Jensen-Shannon divergence (natural log)",                      # x label
      y        = "Count"                                                                      # y label
    ) +                                                                                       # end labs
    theme_minimal()                                                                           # theme
  
  ggsave(file.path(level_plot_dir, paste0("plot_jsd_permutation_null_", level_tag, ".png")), p_jsd_null,  # save plot
         width = 8, height = 4.5, dpi = 200)                                                  # size
  
  #### SINGLE-TOKEN POSTERIOR P(g|w) WITH TYPE-WEIGHTED EVALUATION ####
  if (prior_mode == "uniform") {                                                              # uniform prior branch
    prior_g <- rep(1 / length(labels), length(labels))                                        # P(g) = 1/G
    names(prior_g) <- labels                                                                  # name the vector
  }                                                                                          # end uniform branch
  
  if (prior_mode == "empirical") {                                                            # empirical prior branch
    prior_g <- table(y_true) / length(y_true)                                                 # P(g) proportional to number of persons
    prior_g <- as.numeric(prior_g[labels])                                                    # align with labels order
    names(prior_g) <- labels                                                                  # name the vector
  }                                                                                          # end empirical branch
  
  theta_df <- as_tibble(theta_hat_mat, rownames = "group")                                    # theta as tibble with group row
  theta_long <- theta_df %>%                                                                  # start from theta
    pivot_longer(cols = all_of(vocab), names_to = "token", values_to = "theta_hat")           # long format theta_hat(group, token)
  
  post_long <- theta_long %>%                                                                 # start from theta_hat long
    mutate(prior = prior_g[group]) %>%                                                        # attach P(g)
    mutate(unnorm = theta_hat * prior) %>%                                                    # unnormalized posterior numerator
    group_by(token) %>%                                                                       # within each token
    mutate(post = unnorm / sum(unnorm)) %>%                                                   # P(g|w) normalized
    ungroup()                                                                                 # ungroup
  
  post_wide <- post_long %>%                                                                  # start from posterior long
    select(token, group, post) %>%                                                            # keep only essentials
    pivot_wider(names_from = group, values_from = post) %>%                                   # token x group posterior matrix
    arrange(token)                                                                            # ordering
  
  post_mat <- as.matrix(post_wide %>% select(all_of(labels)))                                 # numeric matrix (V x G)
  
  token_metrics <- tibble(token = post_wide$token) %>%                                        # start metrics table
    mutate(                                                                                   # compute metrics
      level      = level_tag,                                                                 # level tag
      pred_group = labels[max.col(post_mat, ties.method = "first")],                          # predicted group argmax_g P(g|w)
      p_max      = apply(post_mat, 1, max),                                                   # max posterior probability
      entropy    = apply(post_mat, 1, function(p) -sum(p * safe_log(p))),                     # H(G|w) (natural log)
      kld        = apply(post_mat, 1, function(p) sum(p * safe_log(p / prior_g)))             # KL(P(G|w)||P(G))
    ) %>%                                                                                     # end mutate
    mutate(                                                                                   # add type-weighted Bayes accuracy ingredients
      second_max = apply(post_mat, 1, function(p) sort(p, decreasing = TRUE)[2]),             # second largest posterior
      margin     = p_max - second_max                                                         # margin between best and second best
    )                                                                                         # end mutate
  
  acc_type <- mean(token_metrics$p_max)                                                       # type-weighted Bayes accuracy (each token counts once)
  
  acc_tbl <- tibble(                                                                          # table for summary metrics
    level          = level_tag,                                                               # level tag
    acc_type_bayes = acc_type,                                                                # mean_w max_g P(g|w)
    G              = length(labels),                                                          # number of groups
    V              = length(vocab),                                                           # number of tokens
    prior_mode     = prior_mode,                                                              # prior used
    alpha          = alpha                                                                    # smoothing used
  )                                                                                          # end tibble
  
  readr::write_csv(token_metrics, file.path(output.dir, paste0("token_posteriors_metrics_", level_tag, ".csv")))      # save per-token metrics
  readr::write_csv(acc_tbl, file.path(output.dir, paste0("token_level_accuracy_type_weighted_", level_tag, ".csv")))  # save type-weighted accuracy
  
  #### TOP-K TOKENS BY PREDICTED GROUP ####
  topk_tbl <- token_metrics %>%                                                               # start from token metrics
    group_by(pred_group) %>%                                                                  # group by predicted group
    arrange(desc(kld), desc(p_max)) %>%                                                       # rank by informativeness then confidence
    slice_head(n = top_k) %>%                                                                 # take top k
    ungroup() %>%                                                                            # ungroup
    rename(group = pred_group)                                                                # rename for clarity
  
  readr::write_csv(topk_tbl, file.path(output.dir, paste0("topk_tokens_by_group_", level_tag, ".csv")))               # save top-k table
  
  #### HEATMAP OF P(g|w), ORDERED BY KLD ####
  heat_long <- post_long %>%                                                                  # start from posterior long
    left_join(token_metrics %>% select(token, kld), by = "token") %>%                         # bring KLD for ordering
    mutate(token = fct_reorder(token, kld, .desc = TRUE))                                     # reorder tokens by KLD desc
  
  p_heat <- ggplot(heat_long, aes(x = group, y = token, fill = post)) +                       # heatmap plot
    geom_tile() +                                                                             # tiles
    scale_fill_gradient(low = "lightblue", high = "darkblue") +
    labs(                                                                                     # labels
      title    = paste0("Single-token posterior P(group | token) (", level_tag, ")"),         # title
      subtitle = paste0("Tokens ordered by KLD. Type-weighted Bayes accuracy = ", round(acc_type, 3)),  # subtitle
      x        = "Group",                                                                     # x label
      y        = "Token (ordered)",                                                           # y label
      fill     = "P(g|w)"                                                                     # legend
    ) +                                                                                       # end labs
    theme_minimal() +
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1, vjust = 1, margin = margin(t = 8)),
      axis.title.x = element_text(margin = margin(t = 12)),
      plot.margin  = margin(t = 10, r = 10, b = 20, l = 10)
    )
  
  ggsave(file.path(level_plot_dir, paste0("plot_token_posterior_heatmap_", level_tag, ".png")), p_heat,               # save heatmap
         width = 8, height = 10, dpi = 200)                                                   # size
  
  #### OPTIONAL: BARPLOTS OF TOP-K PER GROUP ####
  p_topk <- topk_tbl %>%                                                                      # start from topk table
    mutate(token = fct_reorder(token, kld)) %>%                                               # order within facets by kld
    ggplot(aes(x = token, y = kld)) +                                                         # bar plot
    geom_col() +                                                                              # bars
    coord_flip() +                                                                            # flip for readability
    facet_wrap(~ group, scales = "free_y") +                                                  # one panel per group
    labs(                                                                                     # labels
      title = paste0("Top-k tokens per predicted group (", level_tag, ")"),                    # title
      x     = "Token",                                                                        # x label
      y     = "KLD(token) relative to prior"                                                  # y label
    ) +                                                                                       # end labs
    theme_minimal()                                                                           # theme
  
  ggsave(file.path(level_plot_dir, paste0("plot_topk_tokens_by_group_", level_tag, ".png")), p_topk,                  # save plot
         width = 10, height = 6, dpi = 200)                                                   # size
  
  #### OPTIONAL: PERSON-LEVEL PREDICTION (MULTINOMIAL NAIVE BAYES, LOOCV) ####
  if (do_loocv) {                                                                              # run LOOCV if requested
    n_people <- nrow(X_mat)                                                                    # number of persons
    y_pred <- rep(NA_character_, n_people)                                                     # storage for predictions
    for (i in 1:n_people) {                                                                    # loop over held-out person
      idx_train <- setdiff(1:n_people, i)                                                      # training indices
      X_train <- X_mat[idx_train, , drop = FALSE]                                              # training matrix
      y_train <- y_true[idx_train]                                                             # training labels
      X_test  <- X_mat[i, , drop = TRUE]                                                       # test vector
      
      y_train_fac <- factor(y_train, levels = labels)                                          # force all group levels in training labels
      
      gc_tmp <- rowsum(X_train, group = y_train_fac, reorder = FALSE)                           # group counts from training (only observed groups)
      gc_train <- matrix(0, nrow = length(labels), ncol = length(vocab),                         # allocate full G x V matrix (zeros for missing groups)
                         dimnames = list(labels, vocab))                                        # set dimnames for safe indexing
      
      if (!is.null(rownames(gc_tmp)) && nrow(gc_tmp) > 0) {                                     # guard: copy only if rowsum returned rows
        gc_train[rownames(gc_tmp), ] <- gc_tmp                                                  # paste observed group rows into the full matrix
      }                                                                                         # end guard
      
      Ng_train <- rowSums(gc_train)                                                             # group totals from training
      th_train <- (gc_train + alpha) / (Ng_train + alpha * length(vocab))                       # theta_hat from training (Dirichlet smoothing)
      
      if (prior_mode == "uniform") {                                                           # uniform prior for person-level prediction
        prior_train <- rep(1 / length(labels), length(labels))                                 # P(g)=1/G
        names(prior_train) <- labels                                                           # name vector
      }                                                                                        # end uniform branch
      
      if (prior_mode == "empirical") {                                                         # empirical prior for person-level prediction
        prior_train <- table(y_train_fac) / length(y_train_fac)                                # P(g) proportional to persons in training (zeros allowed)
        prior_train <- as.numeric(prior_train[labels])                                         # align to labels order
        names(prior_train) <- labels                                                           # name vector
      }                                                                                        # end empirical branch
      
      log_score <- rep(NA_real_, length(labels))                                               # score storage
      names(log_score) <- labels                                                               # name scores
      for (g in labels) {                                                                      # loop groups
        thg <- th_train[g, ]                                                                   # theta for group g (always exists now)
        log_score[g] <- safe_log(prior_train[g]) + sum(X_test * safe_log(thg))                 # log P(g) + sum_w x_w log theta_gw
      }                                                                                        # end group loop
      y_pred[i] <- names(which.max(log_score))                                                 # prediction is argmax score
    }                                                                                          # end LOOCV loop
    
    loocv_tbl <- tibble(                                                                       # per-person prediction table
      person_id = person_ids,                                                                  # person id
      y_true    = y_true,                                                                      # true label
      y_pred    = y_pred                                                                       # predicted label
    ) %>%                                                                                      # end tibble
      mutate(correct = (y_true == y_pred))                                                     # correctness flag
    
    acc_person <- mean(loocv_tbl$correct)                                                      # accuracy over persons
    mf1_person <- macro_f1(loocv_tbl$y_true, loocv_tbl$y_pred, labels = labels)                # macro-F1 over persons
    
    perf_tbl <- tibble(                                                                        # performance summary
      accuracy = acc_person,                                                                   # person-level accuracy
      macro_f1 = mf1_person,                                                                   # person-level macro-F1
      n_people = nrow(loocv_tbl),                                                              # sample size
      G        = length(labels),                                                               # number of groups
      alpha    = alpha,                                                                        # smoothing used
      prior_mode = prior_mode                                                                  # prior used
    )                                                                                          # end tibble
    
    readr::write_csv(loocv_tbl, file.path(output.dir, paste0("loocv_person_prediction_", level_tag, ".csv")))          # save per-person results
    readr::write_csv(perf_tbl, file.path(output.dir, paste0("loocv_person_performance_", level_tag, ".csv")))          # save performance summary
  }                                                                                            # end do_loocv
  
list(                                                                                       # return a small summary object
    level = level_tag,                                                                        # level tag
    jsd_obs = jsd_obs,                                                                        # observed JSD stat
    p_value = p_val,                                                                          # permutation p-value
    acc_type = acc_type                                                                       # type-weighted Bayes accuracy
  )                                                                                           # end list
  
}                                                                                              # end function

#### LOAD + STANDARDIZE INPUT ####
set.seed(seed)                                                                                # set seed for reproducibility
raw <- read.csv(input_path, sep=';')                                            # read CSV

stopifnot(all(c("id_persona", "stakeholder_type") %in% names(raw)))                            # check required id/group columns exist

token_level_map <- c(                                                                          # mapping: dataset columns -> analysis tags
  parole_singole      = "singole",                                                             # single words
  token_composto_2    = "composto_2",                                                           # 2-word tokens
  token_composto_3    = "composto_3",                                                           # 3-word tokens
  token_composto_4plus = "composto_4plus"                                                       # 4+ word tokens
)                                                                                              # end map

token_level_map <- token_level_map[names(token_level_map) %in% names(raw)]                     # keep only levels present in the file

stopifnot(length(token_level_map) > 0)                                                         # stop if no token columns found

#### RUN THE FULL PIPELINE FOR EACH TOKEN LEVEL ####
all_summaries <- list()                                                                        # store per-level summaries

for (col_name in names(token_level_map)) {                                                     # loop token columns
  level_tag <- token_level_map[[col_name]]                                                     # analysis tag for this level
  
  dt_long <- raw %>%                                                                           # start from raw
    select(person_id = id_persona, group = stakeholder_type, tokens_raw = all_of(col_name)) %>%# standardize names
    mutate(                                                                                    # enforce types
      person_id = as.character(person_id),                                                     # person id as character
      group     = as.character(group),                                                          # group as character
      tokens_raw = as.character(tokens_raw)                                                     # raw token cell as character
    ) %>%                                                                                      # end mutate
    mutate(token_list = map(tokens_raw, tokenize_cell)) %>%                                    # split each cell into tokens (vector)
    select(-tokens_raw) %>%                                                                    # drop raw string
    unnest(token_list, keep_empty = FALSE) %>%                                                 # expand one row per token
    rename(token = token_list) %>%                                                             # rename to token
    mutate(token = str_squish(token)) %>%                                                      # normalize internal whitespace
    filter(!is.na(token), nzchar(token)) %>%                                                   # drop empty tokens
    count(person_id, group, token, name = "n") %>%                                             # count occurrences per person (handles repeats)
    mutate(n = as.integer(n))                                                                  # ensure integer counts
  
  dt_long <- dt_long %>%                                                                       # start from dt_long
    filter(!is.na(person_id), !is.na(group), !is.na(token), !is.na(n), n >= 0)                 # basic cleaning
  
  if (nrow(dt_long) == 0) {                                                                    # skip if this level has no tokens
    message("Skipping level ", level_tag, " because it has no tokens after cleaning.")        # message
    next                                                                                       # next level
  }                                                                                            # end skip
  
  all_summaries[[level_tag]] <- run_level_analysis(                                            # run full pipeline
    dt_long     = dt_long,                                                                     # long token table
    level_tag   = level_tag,                                                                   # tag
    plot.dir    = plot.dir,                                                                    # plot dir root
    output.dir  = output.dir,                                                                  # output dir root
    alpha       = alpha,                                                                       # smoothing
    prior_mode  = prior_mode,                                                                  # prior mode
    n_perm      = n_perm,                                                                      # permutations
    seed        = seed,                                                                        # seed
    top_k       = top_k,                                                                       # top k
    do_loocv    = do_loocv                                                                     # loocv flag
  )                                                                                            # end call
}                                                                                              # end loop

summary_tbl <- bind_rows(all_summaries)                                                        # combine per-level summaries
readr::write_csv(summary_tbl, file.path(output.dir, "summary_across_levels.csv"))              # save overall summary

#### END ####
cat("Done. Outputs written to: ", output.dir, "\n")                                            # completion message
