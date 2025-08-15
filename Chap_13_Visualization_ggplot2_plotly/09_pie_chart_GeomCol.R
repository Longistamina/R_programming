# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

# ggplot2 does not support pie chart directly, but still can draw pie chart using geom_bar() and coord_polar()
# First, draw a stacked barchart using geom_bar() with y-axis is the count or percentage
# Then, use coord_polar("y", start = 0) to convert this stacked barchart into a pie chart
# After that, can use geom_text() to customize the annoatation text for each slices

# Or can use geom_col() instead of geom_bar(), it also draws bar chart, 
# but it takes the pre-calculated values in a specific column for bar height
# (for geom_bar(), if want to use pre-calculated values, must set stat = "identity")


########################
## Create sample data ##
########################

pie_data <- data.frame(
  category = c("Category A", "Category B", "Category C", "Category D"),
  value = c(25, 35, 20, 20)
)

#####################
## Basic pie chart ##
#####################

ggplot_object <- ggplot(
  data = pie_data,
  mapping = aes(x = "", y = value, fill = category)
)

ggplot_object <- ggplot_object +
  geom_bar(
    stat = "identity", # Set this to use pre-calculated values for bar height
    width = 1,
    color = "white", # Border color between slices
    size = 2
  ) +
  scale_fill_brewer(palette = "Set1", name = "Categories") +
  coord_polar("y", start = 0) + # Convert to polar coordinates (convert stacked bar chart to pie)
  ggtitle("Basic Pie Chart Distribution") +
  theme_void() + # Remove background, axes, etc.
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


#########################################################
## Pie chart with percentage labels and custom styling ##
#########################################################

# Calculate percentages and label positions
pie_data_enhanced <- pie_data %>%
  mutate(
    percentage = round(value / sum(value) * 100, 1),
    label_pos = cumsum(value) - 0.75 * value # Position labels in center of slices
  )

ggplot_object <- ggplot(
  data = pie_data_enhanced,
  mapping = aes(x = "", y = value, fill = category)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_bar(
    stat = "identity", 
    width = 1,
    color = "white",
    size = 2,
    alpha = 0.9
  ) +
  geom_text(
    aes(y = label_pos, label = paste0(percentage, "%")),
    color = "white",
    size = 6,
    fontface = "bold"
  ) +
  coord_polar("y", start = 0) +
  scale_fill_manual(
    values = c("#41b6c4", "#253494", "#c994c7", "#fdae6b"),
    name = "Categories"
  ) +
  ggtitle("Enhanced Pie Chart with Percentage Labels") +
  theme_void() +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5, margin = margin(b = 20)),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    legend.position = "right"
  )

ggplot_object


########################################################
## Donut chart - pie chart variation with center hole ##
########################################################

ggplot_object <- ggplot(
  data = pie_data_enhanced,
  mapping = aes(x = 2, y = value, fill = category) # x = 2 creates the hole
)

ggplot_object <- ggplot_object +
  geom_bar(
    stat = "identity",
    color = "white",
    size = 2,
    alpha = 0.9
  ) +
  geom_text(
    aes(y = label_pos, label = paste0(category, "\n", percentage, "%")),
    color = "black",
    size = 4,
    fontface = "bold"
  ) +
  coord_polar("y", start = 0) +
  xlim(0.5, 2.5) + # Creates the donut hole
  scale_fill_brewer(palette = "Set1", name = "Categories") +
  ggtitle("Donut Chart with Category Labels") +
  theme_void() +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


##################################
## Pie chart using Iris dataset ##
##################################

# Count species frequencies
iris_counts <- iris %>%
  count(Species) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1),
    label_pos = cumsum(n) - 0.5 * n
  )
head(iris_counts)
#      Species  n percentage label_pos
# 1     setosa 50       33.3        25
# 2 versicolor 50       33.3        75
# 3  virginica 50       33.3       125

ggplot_object <- ggplot(
  data = iris_counts,
  mapping = aes(x = "", y = n, fill = Species)
)

ggplot_object <- ggplot_object +
  geom_col(
    color = "black",
    size = 1.5,
    alpha = 0.8
  ) +
  geom_text(
    aes(y = label_pos, label = paste0(Species, "\n", n, " (", percentage, "%)")),
    color = "white",
    size = 5,
    fontface = "bold"
  ) +
  coord_polar("y", start = 0) + # 
  scale_fill_brewer(palette = "Set1", name = "Iris Species") +
  ggtitle("Iris Dataset: Species Distribution") +
  theme_void() +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.position = "none" # Remove legend since labels are on chart
  )

ggplot_object