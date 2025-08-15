# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

data(mpg)

# geom_count() creates scatter plots where point size represents frequency

# geom_count() in ggplot2 works very differently from seaborn.countplot()

# seaborn.countplot() creates bar charts (like histograms for categorical data)
# Shows count of observations in each category
# Equivalent to ggplot2's geom_bar(), not geom_count()

######################
## Basic count plot ##
######################

ggplot_object <- ggplot(
  data = mpg,
  mapping = aes(x = manufacturer, y = class)
)

ggplot_object <- ggplot_object +
  geom_count(
    color = "#253494", # Border color of points
    fill = "#41b6c4", # Fill color of points  
    shape = 21, # Filled circle shape
    alpha = 0.7
  ) +
  scale_size_area(max_size = 8) + # Control maximum point size
  ggtitle("Count Plot: Car Manufacturer vs Class") +
  xlab("Manufacturer") +
  ylab("Class") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 12, face = "bold", angle = 45, hjust = 1),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object


############################################
## Count plot with color-coded categories ##
############################################

ggplot_object <- ggplot(
  data = mpg,
  mapping = aes(
    x = manufacturer,
    y = class,
    color = class # Color points by class
  )
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_count(
    alpha = 0.8,
    show.legend = TRUE
  ) +
  scale_size_area(max_size = 10, name = "Count") +
  scale_color_brewer(palette = "Set1", name = "Vehicle Class") +
  ggtitle("Count Plot: Manufacturer vs Class (Color-Coded)") +
  xlab("Manufacturer") +
  ylab("Vehicle Class") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 12, face = "bold", angle = 45, hjust = 1),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


#####################################################
## Enhanced count plot with shape and fill mapping ##
#####################################################

# Using iris data for a different example
data(iris)

# Create a categorical version of petal length for demonstration
iris_categorical <- iris %>%
  mutate(
    Petal.Length.Cat = case_when(
      Petal.Length < 2 ~ "Short",
      Petal.Length < 5 ~ "Medium", 
      TRUE ~ "Long"
    ),
    Petal.Length.Cat = factor(Petal.Length.Cat, levels = c("Short", "Medium", "Long"))
  )

ggplot_object <- ggplot(
  data = iris_categorical,
  mapping = aes(
    x = Species,
    y = Petal.Length.Cat,
    fill = Species,
    shape = Petal.Length.Cat
  )
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_count(
    color = "black", # Border color
    alpha = 0.8,
    stroke = 1.5 # Border thickness
  ) +
  scale_size_area(max_size = 12, name = "Count") +
  scale_fill_brewer(palette = "Set1", name = "Species") +
  scale_shape_manual(
    values = c("Short" = 21, "Medium" = 22, "Long" = 23), # Circle, square, diamond
    name = "Petal Length"
  ) +
  ggtitle("Enhanced Count Plot: Iris Species vs Petal Length Categories") +
  xlab("Species") +
  ylab("Petal Length Category") +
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


###############################################
## Count plot with custom scaling and labels ##
###############################################

ggplot_object <- ggplot(
  data = mpg,
  mapping = aes(x = drv, y = fl) # Drive type vs fuel type
)

ggplot_object <- ggplot_object +
  geom_count(
    color = "#253494",
    fill = "#41b6c4",
    shape = 21,
    alpha = 0.9
  ) +
  scale_size_continuous(
    name = "Number of\nObservations",
    range = c(3, 15), # Custom size range
    breaks = c(5, 10, 20, 50), # Custom legend breaks
    labels = c("5", "10", "20", "50+")
  ) +
  scale_x_discrete(
    labels = c("4" = "4WD", "f" = "Front", "r" = "Rear")
  ) +
  scale_y_discrete(
    labels = c("c" = "CNG", "d" = "Diesel", "e" = "Ethanol", "p" = "Premium", "r" = "Regular")
  ) +
  ggtitle("Count Plot: Drive Type vs Fuel Type") +
  xlab("Drive Type") +
  ylab("Fuel Type") +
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