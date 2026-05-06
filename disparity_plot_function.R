# disparity_plot_function.R
# ─────────────────────────────────────────────────────────────────────────────
# Computes and plots Black-to-white infant mortality disparity ratios by state.
# Author: Yahia Atiqzai
# Data:   CDC WONDER Linked Birth/Infant Death Records (2017–2021)
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)

# ── compute_and_plot_disparity() ──────────────────────────────────────────────
# Arguments:
#   df          : data frame with columns: state, race, imr
#   top_n       : number of states to display (default: all)
#   title       : plot title string
#   caption_src : data source text for caption
#
# Returns: a ggplot2 object

compute_and_plot_disparity <- function(df,
                                       top_n       = Inf,
                                       title       = "Black-to-White Infant Mortality Ratio by State",
                                       caption_src = "CDC WONDER Linked Birth/Infant Death Records") {

  # ── Step 1: Pivot to wide format so each state has one row ──────────────────
  disparity <- df |>
    filter(race %in% c("Non-Hispanic Black", "Non-Hispanic White")) |>
    select(state, race, imr) |>
    pivot_wider(names_from  = race,
                values_from = imr) |>
    rename(black_imr = `Non-Hispanic Black`,
           white_imr = `Non-Hispanic White`) |>

    # ── Step 2: Drop states with suppressed data for either group ────────────
    filter(!is.na(black_imr), !is.na(white_imr)) |>

    # ── Step 3: Compute the disparity ratio and absolute gap ─────────────────
    mutate(
      disparity_ratio = black_imr / white_imr,
      disparity_gap   = black_imr - white_imr
    ) |>

    # ── Step 4: Optionally limit to top N states by ratio ────────────────────
    arrange(desc(disparity_ratio)) |>
    slice_head(n = if (is.infinite(top_n)) n() else top_n) |>

    # ── Step 5: Reorder state factor for descending plot layout ──────────────
    mutate(state = fct_reorder(state, disparity_ratio))

  # ── Step 6: Build the dot plot ───────────────────────────────────────────────
  ggplot(disparity, aes(x = disparity_ratio, y = state)) +

    # Horizontal segment from parity (1) to the ratio value
    geom_segment(aes(xend = 1, yend = state),
                 color     = "grey78",
                 linewidth = 0.45) +

    # Dot colored by severity of disparity
    geom_point(aes(color = disparity_ratio), size = 3.2) +

    # Reference line at 1 = parity
    geom_vline(xintercept = 1,
               linetype   = "dashed",
               color      = "grey50",
               linewidth  = 0.5) +

    # Ratio label to the right of each dot
    geom_text(aes(label = number(disparity_ratio, accuracy = 0.01)),
              hjust  = -0.35,
              size   = 2.8,
              color  = "grey30") +

    # Color scale: orange → dark red for increasing disparity
    scale_color_gradient(low   = "#F4A460",
                         high  = "#8B0000",
                         guide = "none") +

    scale_x_continuous(
      breaks = seq(1, ceiling(max(disparity$disparity_ratio)) + 0.5, 0.5),
      limits = c(0.8, max(disparity$disparity_ratio) + 0.5),
      labels = number_format(accuracy = 0.1)
    ) +

    labs(
      title    = title,
      subtitle = "A ratio of 2.0 means Black infants die at twice the rate of white infants",
      x        = "Black IMR \u00f7 White IMR",
      y        = NULL,
      caption  = paste0("Source: ", caption_src,
                        "\nStates with suppressed data for either group excluded.")
    ) +

    theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      plot.subtitle    = element_text(color = "grey40", size = 10),
      plot.caption     = element_text(color = "grey55", size = 8, hjust = 0),
      axis.text.y      = element_text(size = 7.5),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey92")
    )
}

# ── Usage ─────────────────────────────────────────────────────────────────────
# source("disparity_plot_function.R")
# compute_and_plot_disparity(df)             # all states
# compute_and_plot_disparity(df, top_n = 20) # top 20 only
# ggsave("disparity_plot.pdf", width = 7, height = 9)
