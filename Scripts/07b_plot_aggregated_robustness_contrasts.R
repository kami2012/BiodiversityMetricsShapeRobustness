rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)
library(ggplot2)
library(patchwork)

## ============================================================================ ##
## Aggregated robustness contrasts across scale, dimension and weighting
## ============================================================================ ##


#--------------
## Load data ##
#--------------

aggregated_contrasts <- readRDS(
  "Data/robustness_bootstrap_aggregated_contrasts.rds"
)

scale_data <- aggregated_contrasts$scale

dimension_data <- aggregated_contrasts$dimension

weighting_data <- aggregated_contrasts$weighting


# Validate number of contrasts

stopifnot(
  nrow(scale_data) == 9,
  nrow(dimension_data) == 6,
  nrow(weighting_data) == 18
)


#----------------------
## Plotting settings ##
#----------------------

component_cols <- c(
  scale = "grey40",
  AD = "#d73027",
  BD = "#0072F5"
)

component_shapes <- c(
  AD = 16,
  BD = 16
)

diversity_order <- c("TD", "FD", "PD")

hill_order_levels <- c("q0", "q1", "q2")

dimension_order <- c(
  "FD - TD",
  "PD - TD",
  "PD - FD"
)

weighting_order <- c(
  "q1 - q0",
  "q2 - q0",
  "q2 - q1"
)

x_limits <- c(-1, 1)

x_breaks <- seq(-1, 1, by = 0.5)


# Define common plotting theme

contrast_theme <- theme_classic(
  base_size = 11,
  base_family = "sans"
) +
  theme(
    panel.grid.major.x = element_line(
      colour = "grey85",
      linetype = "dotted",
      linewidth = 0.3
    ),
    panel.grid.major.y = element_blank(),
    
    axis.title.y = element_blank(),
    
    axis.text = element_text(
      colour = "black"
    ),
    
    strip.background = element_blank(),
    
    strip.text.y = element_text(
      angle = 0,
      face = "bold",
      size = 10
    ),
    
    strip.text.y.left = element_text(
      angle = 0,
      face = "bold",
      size = 10
    ),
    
    panel.spacing.y = grid::unit(0.7, "lines"),
    
    plot.title = element_text(
      face = "bold",
      size = 12
    ),
    
    plot.subtitle = element_text(
      size = 10,
      colour = "black"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_blank(),
    
    legend.text = element_text(size = 10)
  )


#----------------------
## Panel A - Scale ##
#----------------------

scale_data <- scale_data %>%
  mutate(
    diversity = factor(
      diversity,
      levels = diversity_order
    ),
    hill_order = factor(
      hill_order,
      levels = rev(hill_order_levels)
    )
  )


p_scale <- ggplot(
  scale_data,
  aes(
    x = delta_r2,
    y = hill_order
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey40",
    linewidth = 0.5
  ) +
  geom_errorbar(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    orientation = "y",
    width = 0,
    linewidth = 0.7,
    colour = component_cols["scale"]
  ) +
  geom_point(
    size = 2.0,
    colour = component_cols["scale"]
  ) +
  facet_grid(
    diversity ~ .,
    scales = "free_y",
    space = "free_y",
    switch = "y"
  ) +
  scale_x_continuous(
    limits = x_limits,
    breaks = x_breaks
  ) +
  labs(
    title = "A  Scale",
    subtitle = "BD - AD",
    x = expression(Delta * R^2)
  ) +
  contrast_theme


print(p_scale)


#--------------------------
## Panel B - Dimension ##
#--------------------------

dimension_data <- dimension_data %>%
  mutate(
    component = factor(
      component,
      levels = c("AD", "BD")
    ),
    contrast = factor(
      contrast,
      levels = rev(dimension_order)
    )
  )


p_dimension <- ggplot(
  dimension_data,
  aes(
    x = delta_r2,
    y = contrast,
    colour = component,
    shape = component
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey40",
    linewidth = 0.5
  ) +
  geom_errorbar(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    orientation = "y",
    width = 0,
    linewidth = 0.7
  ) +
  geom_point(
    size = 2.0,
    stroke = 1
  ) +
  facet_grid(
    component ~ .,
    scales = "free_y",
    space = "free_y",
    switch = "y"
  ) +
  scale_colour_manual(
    values = component_cols
  ) +
  scale_shape_manual(
    values = component_shapes
  ) +
  scale_x_continuous(
    limits = x_limits,
    breaks = x_breaks
  ) +
  labs(
    title = "B  Dimension",
    subtitle = "Pairwise dimension contrasts",
    x = expression(Delta * R^2)
  ) +
  contrast_theme


print(p_dimension)


#--------------------------
## Panel C - Weighting ##
#--------------------------

weighting_data <- weighting_data %>%
  mutate(
    component = factor(
      component,
      levels = c("AD", "BD")
    ),
    diversity = factor(
      diversity,
      levels = c("TD", "FD", "PD")
    ),
    contrast = factor(
      contrast,
      levels = c(
        "q2 - q1",
        "q2 - q0",
        "q1 - q0"
      )
    )
  )


# Vertical offset between AD and BD

dodge_position <- position_dodge(
  width = 0.50,
  orientation = "y"
)


p_weighting <- ggplot(
  weighting_data,
  aes(
    x = delta_r2,
    y = contrast,
    colour = component,
    shape = component,
    group = component
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey40",
    linewidth = 0.5
  ) +
  geom_errorbar(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    orientation = "y",
    position = dodge_position,
    width = 0,
    linewidth = 0.7
  ) +
  geom_point(
    position = dodge_position,
    size = 2.0,
    stroke = 1
  ) +
  facet_grid(
    diversity ~ .,
    scales = "free_y",
    space = "free_y",
    switch = "y"
  ) +
  scale_colour_manual(
    values = component_cols
  ) +
  scale_shape_manual(
    values = component_shapes
  ) +
  scale_x_continuous(
    limits = x_limits,
    breaks = x_breaks
  ) +
  labs(
    title = "C  Weighting",
    subtitle = "Pairwise Hill-order contrasts",
    x = expression(Delta * R^2)
  ) +
  contrast_theme


print(p_weighting)


#----------------------
## Combine panels ##
#----------------------

figure_combined <- (
  p_scale |
    p_dimension |
    p_weighting
) +
  plot_layout(
    widths = c(1, 1, 1.2),
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom"
  )


print(figure_combined)


#-----------------
## Save figure ##
#-----------------

ggsave(
  filename = "Plots/robustness_aggregated_contrasts.png",
  plot = figure_combined,
  width = 235,
  height = 140,
  units = "mm",
  dpi = 1000,
  bg = "white"
)