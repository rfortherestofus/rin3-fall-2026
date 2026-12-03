library(tidyverse)
library(palmerpenguins)

# Theme -------------------------------------------------------------------

# Plots -------------------------------------------------------------------

ggplot(
  data = penguins,
  aes(
    x = bill_length_mm,
    y = bill_depth_mm
  )
) +
  geom_point()
