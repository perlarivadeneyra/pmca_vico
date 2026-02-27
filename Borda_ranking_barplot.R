# --- Packages ---
library(ggplot2)
library(dplyr)
library(scales)
library(ggsci)
library(tibble)

# --- Data ---
df <- tibble(
  alternative = c(
    "Environmental conservation\nand restoration actions",
    "Nature trail",
    "Grassing optimisation",
    "BAU"
  ),
  borda_score = c(57, 45, 31, 17)
) %>%
  mutate(
    pct_of_best = borda_score / max(borda_score),
    pct_label   = percent(pct_of_best, accuracy = 1)
  ) %>%
  arrange(desc(borda_score)) %>%
  mutate(alternative = factor(alternative, levels = alternative))

# --- Extract NPG palette (same used in boxplot) ---
npg_cols <- pal_npg("nrc")(4)

# Order in NPG:
# 1 = red
# 2 = light blue
# 3 = green
# 4 = dark blue

# --- Plot ---
p <- ggplot(df, aes(x = alternative, y = pct_of_best, fill = alternative)) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = pct_label),
    vjust = -0.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1.08),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(
    values = c(
      "BAU" = npg_cols[1],
      "Grassing optimisation" = npg_cols[2],
      "Environmental conservation\nand restoration actions" = npg_cols[3],
      "Nature trail" = npg_cols[4]
    )
  ) +
  guides(fill = "none") +
  labs(
    x = NULL,
    y = "Score relative to the highest-ranked alternative"
  ) +
  theme_minimal(base_size = 20) +
  theme(
    plot.title.position = "plot",
    axis.text.x = element_text(size = 16),
    panel.grid.major.x = element_blank()
  )

p

# --- Save ---
ggsave(
  "PMCA_BORDA_ranking_barplot.png",
  p,
  width = 8,
  height = 4.5,
  dpi = 300
)