# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

#########################################
## facet_grid: Split plots into panels ##
#########################################

data(mpg)

# Basic facet_grid with one variable[5]
ggplot_object <- ggplot(
  data = mpg,
  mapping = aes(x = displ, y = hwy, color = class)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_point(size = 2, alpha = 0.7) +
  # Split by drive type in columns[5]
  facet_grid(. ~ drv) + # . ~ var creates columns[5]
  scale_color_brewer(palette = "Set1", name = "Vehicle Class") +
  ggtitle("Highway MPG vs Engine Displacement by Drive Type") +
  xlab("Engine Displacement (L)") +
  ylab("Highway MPG") +
  theme(
    plot.title = element_text(color = "#123e96", size = 20, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 14, face = "bold", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(color = "black", size = 14, face = "bold", margin = margin(r = 10)),
    axis.text.y = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    strip.text = element_text(size = 12, face = "bold") # Panel labels
  )

ggplot_object


###################################
## facet_grid with two variables ##
###################################

# Create comprehensive business data
set.seed(123) # For reproducible results

business_data <- expand.grid(
  Region = c("North", "South", "East", "West"),
  Quarter = c("Q1", "Q2", "Q3", "Q4"),
  Product = c("Laptops", "Phones", "Tablets")
) %>%
  mutate(
    Sales = case_when(
      Region == "North" & Quarter == "Q4" ~ round(runif(n(), 80, 120)),
      Region == "South" & Quarter %in% c("Q2", "Q3") ~ round(runif(n(), 70, 110)),
      Region == "East" ~ round(runif(n(), 60, 100)),
      TRUE ~ round(runif(n(), 40, 90))
    ),
    Month_in_Quarter = rep(1:3, length.out = n())
  )

ggplot_object <- ggplot(
  data = business_data,
  mapping = aes(x = Month_in_Quarter, y = Sales, color = Product)
)

ggplot_object <- ggplot_object +
  geom_point(size = 3, alpha = 0.8) +
  # Rows = Quarter, Columns = Region[1]
  facet_grid(Quarter ~ Region) + # Creates 4x4 grid (4 quarters × 4 regions)[1]
  scale_color_manual(
    values = c("#253494", "#41b6c4", "#FF6B6B"),
    name = "Product"
  ) +
  scale_x_continuous(breaks = 1:3, labels = c("Month 1", "Month 2", "Month 3")) +
  ggtitle("Sales Performance by Region and Quarter") +
  xlab("Month in Quarter") +
  ylab("Sales (Units)") +
  theme(
    plot.title = element_text(color = "#123e96", size = 20, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 14, face = "bold", margin = margin(t = 10)),
    axis.text.x = element_text(size = 10, face = "bold"),
    axis.title.y = element_text(color = "black", size = 14, face = "bold", margin = margin(r = 10)),
    axis.text.y = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    strip.text = element_text(size = 11, face = "bold") # Panel labels
  )

ggplot_object


#############################################
## facet_grid with free scales and margins ##
#############################################

# Create diverse datasets for demonstration
diverse_data <- data.frame(
  Category = rep(c("Revenue", "Users", "Orders"), each = 20),
  Metric_Type = rep(c("Actual", "Target"), 30),
  Time_Period = rep(1:10, 6),
  Value = c(
    # Revenue data (thousands)
    runif(10, 450, 550), runif(10, 500, 600), # Actual vs Target
    # Users data (thousands) 
    runif(10, 12, 18), runif(10, 15, 20),     # Actual vs Target
    # Orders data (units)
    runif(10, 1200, 1800), runif(10, 1500, 2000) # Actual vs Target
  )
)

ggplot_object <- ggplot(
  data = diverse_data,
  mapping = aes(x = Time_Period, y = Value, color = Metric_Type)
)

ggplot_object <- ggplot_object +
  geom_line(size = 1.5, alpha = 0.8) +
  geom_point(size = 3) +
  # Free scales allow different Y-axis ranges[6]
  facet_grid(Category ~ ., scales = "free_y", margins = TRUE) + # Add margins[8]
  scale_color_manual(
    values = c("Actual" = "#253494", "Target" = "#FF6B6B"),
    name = "Metric Type"
  ) +
  ggtitle("Business Metrics: Actual vs Target (Free Y-Scales)") +
  xlab("Time Period") +
  ylab("Value") +
  theme(
    plot.title = element_text(color = "#123e96", size = 20, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 14, face = "bold", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(color = "black", size = 14, face = "bold", margin = margin(r = 10)),
    axis.text.y = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    strip.text = element_text(size = 12, face = "bold")
  )

ggplot_object
