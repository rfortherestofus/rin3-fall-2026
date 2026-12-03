library(tidyverse)
library(palmerpenguins)

# Theme -------------------------------------------------------------------

theme_dk <- function(chart_type) {
  my_theme <-
    theme_minimal() +
    theme(
      axis.title = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot"
    )

  if (chart_type == "Scatterplot") {
    my_theme <-
      my_theme +
      theme(axis.title = element_text())
  }

  if (chart_type == "Bar Chart") {
    my_theme <-
      my_theme +
      theme(
        panel.grid.major.x = element_blank()
      )
  }

  my_theme
}

# Colors -----------------------------------------------------------------

scale_color_rru <- function(number_of_colors) {
  if (number_of_colors == 2) {
    my_brand_colors <-
      c(
        "#6cabdd",
        "#ff7400"
      )
  }

  if (number_of_colors == 3) {
    my_brand_colors <-
      c(
        "#6cabdd",
        "#ff7400",
        "darkgreen"
      )
  }

  scale_color_manual(
    values = my_brand_colors
  )
}

# Plots -------------------------------------------------------------------

penguins |>
  count(island) |>
  ggplot(
    aes(
      x = island,
      y = n
    )
  ) +
  geom_col() +
  theme_dk(chart_type = "Bar Chart")


ggplot(
  data = penguins,
  aes(
    x = bill_length_mm,
    y = bill_depth_mm
  )
) +
  geom_point() +
  theme_dk(chart_type = "Scatterplot") +
  labs(
    title = "Scatterplot of bill length and bill depth among Palmer Penguins",
    x = "Bill Length",
    y = "Bill Depth"
  )
