# =============================================================================
# 36-315 FINAL PROJECT - SHARED SETUP
# Everyone sources this file. Do not duplicate data cleaning in your own script.
# If you need a different sample for your question, start FROM `ufc_raw` and
# document your filter in the report (see "Sample scope" in report.qmd).
# =============================================================================
suppressMessages({
  library(tidyverse); library(viridis); library(patchwork); library(dendextend)
})

# ---- Shared look: every graph in the report uses this ------------------------
theme_315 <- function(base_size = 13) {
  theme_bw(base_size = base_size) +
    theme(plot.title    = element_text(face = "bold", size = base_size + 3),
          plot.subtitle = element_text(colour = "grey30", size = base_size - 2.5),
          plot.caption  = element_text(colour = "grey40", size = base_size - 5.5, hjust = 0),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92"),
          legend.position = "bottom")
}
theme_set(theme_315())

# Division order, lightest -> heaviest. Use this EVERYWHERE so the eight graphs
# order their divisions identically.
div_order <- c("Women's Strawweight","Women's Flyweight","Flyweight",
               "Women's Bantamweight","Bantamweight","Featherweight",
               "Lightweight","Welterweight","Middleweight",
               "Light Heavyweight","Heavyweight")

# Shared palette keyed to division, so a colour means the same thing in every graph.
pal_div <- viridis(11, option = "mako", begin = 0.08, end = 0.80, direction = -1)
names(pal_div) <- div_order

# ---- The data ----------------------------------------------------------------
# The raw CSV is deliberately NOT in the repository (it is 3.3 MB, and our team
# plan says large raw files stay out of version control). It downloads itself on
# first run and is cached locally thereafter.
ufc_csv <- "ultimate_ufc_dataset.csv"
if (!file.exists(ufc_csv)) {
  message("Downloading the UFC dataset (3.3 MB, one time only)...")
  download.file(
    paste0("https://raw.githubusercontent.com/rfordatascience/tidytuesday/",
           "main/data/2026/2026-07-07/ultimate_ufc_dataset.csv"),
    destfile = ufc_csv, mode = "wb", quiet = TRUE
  )
}
ufc_raw <- read_csv(ufc_csv, show_col_types = FALSE)

# BASE SAMPLE: every fight with a decided winner and a known division.
# This is the default. Use it unless your question needs something narrower.
ufc <- ufc_raw |>
  filter(winner %in% c("Red", "Blue"), weight_class %in% div_order) |>
  mutate(weight_class = factor(weight_class, levels = div_order),
         minutes = total_fight_time_secs / 60)

# SAM'S NARROWER SAMPLE: standard three-round bouts only, so every fight has the
# same 15 minutes available. Required for the fight-length question; NOT the
# default for anyone else.
#   - 9 rows are labelled three-round but ran past 15 min and ended in round 5;
#     their round count is wrong, so the 900-second limit drops them.
bouts3 <- ufc |>
  filter(!is.na(total_fight_time_secs), no_of_rounds == 3,
         total_fight_time_secs <= 900) |>
  mutate(went_distance = total_fight_time_secs > 890)

# Per-division timing signature (timing only - finishing METHOD is Jacob's).
profile <- bouts3 |>
  group_by(weight_class) |>
  summarize(n           = n(),
            pct_r1      = 100 * mean(finish_round == 1 & !went_distance, na.rm = TRUE),
            pct_r2      = 100 * mean(finish_round == 2 & !went_distance, na.rm = TRUE),
            pct_r3_stop = 100 * mean(finish_round == 3 & !went_distance, na.rm = TRUE),
            pct_dist    = 100 * mean(went_distance),
            .groups = "drop")

sig <- profile |> select(pct_r1, pct_r2, pct_r3_stop, pct_dist) |> as.matrix()
rownames(sig) <- profile$weight_class
hc <- hclust(dist(scale(sig)), method = "complete")

# NOTE on finish_round_time: the raw column is mis-parsed as hms, so "5:00"
# reads as 18000. Divide by 60 to get seconds into the round.
