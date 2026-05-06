# Exemplary Code: Racial Disparity Ratio Visualization

## What This Code Does

This function takes a cleaned infant mortality dataset and produces a **disparity ratio
dot plot** — a publication-ready visualization that compares Black and white infant
mortality rates at the state level and expresses the gap as a ratio. It combines data
wrangling and visualization into a single, reusable pipeline using tidyverse idioms.

The function demonstrates several skills in one compact chunk: reshaping data with
`pivot_wider`, computing a derived variable (the ratio), reordering factor levels for
clean plot sorting, building a multi-layer `ggplot2` graphic with segment + point
geometry, and applying a polished custom theme. The output requires no post-processing
— it renders as a finished, annotated chart ready for a report or slide deck.

What makes this chunk worth highlighting is its **composability**: by wrapping the
pipeline in a function that accepts a data frame and optional parameters, the same code
can be reused across datasets, years, or outcome variables without modification. This
is the kind of thinking that separates scripted one-off analysis from production-quality
analytical work.

---

## The Code

```r
library(tidyverse)

# ── compute_and_plot_disparity() ───────────────────────────────────────────────
# Takes a data frame with columns: state, race, imr (infant mortality rate)
# Returns a ggplot2 dot plot of the Black-to-white IMR disparity ratio by state.
#
# Arguments:
#   df          : data frame (state × race × imr)
#   top_n       : number of states to show (default: all)
#   title       : plot title string
#   caption_src : data source string for caption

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

    # Horizontal segment from 1 (parity) to the ratio value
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

    # Ratio label next to each dot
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
      x        = "Black IMR ÷ White IMR",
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

# ── Usage example ─────────────────────────────────────────────────────────────
# Assuming `df` has columns: state, race, imr
# (same format produced by the wrangling in ps2_infant_mortality.qmd)

compute_and_plot_disparity(df, top_n = 25)
```

---

## Output

Running `compute_and_plot_disparity(df, top_n = 25)` on the CDC WONDER infant mortality
data produces the chart below — a sorted dot plot showing the 25 states with the largest
Black-to-white infant mortality ratios. Each dot represents one state; the horizontal
segment shows the distance from parity (ratio = 1.0); color intensity encodes severity.

The chart reveals that **no state achieves parity**: in every state with sufficient data,
Black infants die at a higher rate than white infants. Several Midwestern states —
Wisconsin, Minnesota, and Illinois — show ratios exceeding 3.0 despite having relatively
low *overall* mortality rates, a finding that would be invisible in aggregate statistics
and only surfaces through this race-stratified lens.

> **Note:** The rendered chart is visible on page 8 of `ps2_infant_mortality.pdf`
> in the PS2 repository.

---

## Files

| File | Description |
|------|-------------|
| `disparity_plot_function.R` | Standalone R script — copy and source to use the function |
| `README.md` | This file |

## Requirements

```r
install.packages("tidyverse")  # includes ggplot2, dplyr, tidyr, scales, forcats
```
