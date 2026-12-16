library(tidyverse)
library(ggridges)
install.packages("ggridges")

# ------------------------------------------------------------
# Config: adjust these to match your data
# ------------------------------------------------------------

data_path     <- "~/Plant research/R/calculated_data_frames/yearly_FT_summary.csv"   # your file
out_path      <- "~/Plant research/R/graphs/ridgeline.png"


year_col        <- "Year"
month_col       <- "Month"          # abbreviations like "Jan", "Feb"
value_col       <- "avg_FT_days"

start_month     <- 9                # 9 = September
group_by_season <- TRUE             # TRUE = Sep-Aug seasons, FALSE = calendar years
trim_partial    <- TRUE             # drop partial seasons at the ends
smooth_curves   <- TRUE             # spline-smooth each ridge
overlap         <- 1              # larger = more overlap between ridges

ridge_every     <- 5                # draw one ridge every N years (1 = all years)
ridge_anchor    <- 1955             # a year that is included; others follow after
# ------------------------------------------------------------
# Read in data
# ------------------------------------------------------------

ft_data <- read_csv(data_path, show_col_types = FALSE)


# ------------------------------------------------------------
# Clean up: month names to numbers, then shift to start at Sep
# ------------------------------------------------------------

ft_clean <- ft_data |>
  ungroup() |>
  transmute(
    year  = as.integer(.data[[year_col]]),
    month = match(str_sub(.data[[month_col]], 1, 3), month.abb),
    value = as.numeric(.data[[value_col]])
  ) |>
  filter(!is.na(year), !is.na(month)) |>
  mutate(
    # position on the x-axis: Sep = 1, Oct = 2, ... Aug = 12
    x_month = (month - start_month) %% 12 + 1,
    # which ridge the row belongs to
    ridge_year = if (group_by_season) {
      if_else(month >= start_month, year, year - 1L)
    } else {
      year
    }
  )

if (group_by_season && trim_partial) {
  ft_clean <- ft_clean |>
    filter(
      ridge_year >= min(year),
      ridge_year <= max(year) - 1
    )
}

ft_plot_data <- ft_clean |>
  filter((ridge_year - ridge_anchor) %% ridge_every == 0)


# ------------------------------------------------------------
# Ridgeline plot
# ------------------------------------------------------------

# add missing months within each ridge (no FT days = 0)
df_full <- ft_plot_data |>
  select(ridge_year, x_month, value) |>
  group_by(ridge_year) |>
  tidyr::complete(
    x_month = 1:12,
    fill = list(value = 0)
  ) |>
  mutate(value = replace_na(value, 0)) |>
  arrange(ridge_year, x_month) |>
  ungroup()



# order for the ridgeline plot (most recent at the bottom)
years_ord <- sort(unique(df_full$ridge_year), decreasing = TRUE)


# spacing between ridges
gap <- max(df_full$value, na.rm = TRUE) / overlap

year_positions <- tibble(
  ridge_year = years_ord,
  y_pos = seq_along(years_ord) * gap
) |>
  mutate(
    label = if (group_by_season) {
      paste0(ridge_year, "-", str_sub(ridge_year + 1, 3, 4))
    } else {
      as.character(ridge_year)
    }
  )


# add plotting position for each ridge
df_plot <- df_full |>
  left_join(year_positions, by = "ridge_year")

# month labels in the shifted order (Sep, Oct, ..., Aug)
month_labels <- month.abb[(seq_len(12) + start_month - 2) %% 12 + 1]


ridgeline_plot <-
  ggplot(
    df_plot,
    aes(
      x = x_month,
      y = y_pos,
      height = value,
      group = ridge_year
    )
  ) +
  geom_ridgeline(
    fill = "#4e79a7",
    color = "#2f4e7a",
    linewidth = 0.10,
    scale = 1
  ) +
  geom_ridgeline(
    color = "grey",
    linewidth = 0.10,
    fill = NA
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month_labels,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = year_positions$y_pos,
    labels = year_positions$label
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = "Annual distribution of freeze-thaw days",
    subtitle = if (group_by_season) {
      paste0(
        "Average freeze-thaw days per month, September-August seasons, every ",
        ridge_every, " years."
      )
    } else {
      paste0(
        "Average freeze-thaw days per month, every ",
        ridge_every, " years."
      )
    },
    caption = "Data collected from NOAA"
  ) +
  theme_minimal(base_size = 12)


# show plot
ridgeline_plot


# export
ggsave(
  out_path,
  plot = ridgeline_plot,
  width = 10,
  height = 8,
  dpi = 300
)