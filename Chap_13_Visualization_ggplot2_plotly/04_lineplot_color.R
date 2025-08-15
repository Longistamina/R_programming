# https://colorbrewer2.org/#

# line plot with geom_line() is useful for visualizing time-series data

library(tidyverse)
library(ggthemes)

# Create sample time series data for demonstration
set.seed(123)
time_data <- data.frame(
  time_point = 1:20,
  measurement = cumsum(rnorm(20, mean = 0.5, sd = 1)) + 10
)

# Explain "cumsum(rnorm(20, mean = 0.5, sd = 1)) + 10"
## "rnorm(20, mean = 0.5, sd = 1)" generates 20 random numbers from a normal distribution (example: [0.8, -0.2, 1.3, 0.1, 1.5, -0.3, ...])
## "cumsum(...)" calculates the cumulative sum of those random numbers (example: [0.8, 0.6, 1.9, 2.0, ...])
## "+10" adds 10 to every element in the cumulative sum (example: [10.8, 10.6, 11.9, 12.0, ...])


######################
## Single line plot ##
######################

ggplot_object <- ggplot(
  data = time_data,
  mapping = aes(x = time_point, y = measurement)
)

ggplot_object <- ggplot_object +
  geom_line(
    color = "#253494", # Line color
    size = 1.5, # Line thickness
    linetype = "solid" # Line type
  ) +
  geom_point(
    color = "#41b6c4", # Point color
    size = 3, # Point size
    alpha = 0.8
  ) +
  ggtitle("Single Line Plot: Measurement Over Time") +
  xlab("Time Point") +
  ylab("Measurement Value") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object


#######################################################
## Multiple line plots: Trends by Categorical Groups ##
#######################################################

# Create grouped time series data
set.seed(123)
grouped_data <- data.frame(
  time_point = rep(1:15, 3),
  species = rep(c("setosa", "versicolor", "virginica"), each = 15),
  avg_measurement = c(
    cumsum(rnorm(15, mean = 0.3, sd = 0.8)) + 5,   # setosa
    cumsum(rnorm(15, mean = 0.5, sd = 0.9)) + 7,   # versicolor  
    cumsum(rnorm(15, mean = 0.7, sd = 1.0)) + 9    # virginica
  )
)

ggplot_object <- ggplot(
  data = grouped_data,
  mapping = aes(
    x = time_point,
    y = avg_measurement,
    group = species, # Group lines by species
    color = species  # Color lines by species
  )
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_line(
    size = 1.8,
    alpha = 0.9
  ) +
  geom_point(
    size = 2.5,
    alpha = 0.8
  ) +
  scale_color_brewer(palette = "Set1", name = "Species") +
  ggtitle("Multiple Line Plot: Species Trends Over Time") +
  xlab("Time Point") +
  ylab("Average Measurement") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


#####################################################
## Line plot with different line types and markers ##
#####################################################

ggplot_object <- ggplot(
  data = grouped_data,
  mapping = aes(
    x = time_point,
    y = avg_measurement,
    group = species,
    color = species,
    linetype = species # Different line types for each species
  )
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_line(size = 1.5, alpha = 0.9) +
  geom_point(
    aes(shape = species), # Different shapes for each species
    size = 3,
    alpha = 0.9
  ) +
  scale_color_brewer(palette = "Set1", name = "Species") +
  scale_linetype_manual(
    values = c("solid", "dashed", "dotted"),
    name = "Species"
  ) +
  scale_shape_manual(
    values = c(16, 17, 18), # Circle, triangle, diamond
    name = "Species"
  ) +
  ggtitle("Enhanced Line Plot: Multiple Styles by Species") +
  xlab("Time Point") +
  ylab("Average Measurement") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object
