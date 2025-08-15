# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

# geom_abline(): Lines specified by slope and intercept
# geom_hline(): Horizontal line
# geom_vline(): Vertical line

data(mtcars)

###########################
## Basic reference lines ##
###########################

ggplot_object <- ggplot(
  data = mtcars,
  mapping = aes(x = wt, y = mpg)
)

ggplot_object <- ggplot_object +
  geom_point(
    size = 3,
    alpha = 0.7,
    color = "#253494"
  ) +
  # Horizontal line at y = 20 (average MPG threshold)
  geom_hline(
    yintercept = 20,
    color = "#FF0000",
    linetype = "dashed",
    size = 1.5
  ) +
  # Vertical line at x = 3.5 (weight threshold)
  geom_vline(
    xintercept = 3.5,
    color = "#00AA00",
    linetype = "dotted", 
    size = 1.5
  ) +
  # Diagonal line (regression line manually specified)
  geom_abline(
    slope = -5.34,
    intercept = 37.29,
    color = "#41b6c4",
    linetype = "solid",
    size = 2
  ) +
  ggtitle("Car Weight vs MPG with Reference Lines") +
  xlab("Weight (1000 lbs)") +
  ylab("Miles Per Gallon") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object


##########################################
## Multiple reference lines with labels ##
##########################################

# Create sales performance data
sales_data <- data.frame(
  month = 1:12,
  actual_sales = c(45, 52, 48, 60, 75, 89, 92, 88, 72, 65, 58, 85),
  target_sales = 70
)

ggplot_object <- ggplot(
  data = sales_data,
  mapping = aes(x = month, y = actual_sales)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_line(
    color = "#253494",
    size = 2,
    alpha = 0.8
  ) +
  geom_point(
    color = "#41b6c4",
    size = 4
  ) +
  # Target line (horizontal)
  geom_hline(
    yintercept = 70,
    color = "#FF0000",
    linetype = "dashed",
    size = 2
  ) +
  # Performance zones (multiple horizontal lines)
  geom_hline(
    yintercept = c(50, 80, 90),
    color = c("#FFA500", "#00AA00", "#0066CC"),
    linetype = c("dotted", "dotdash", "twodash"),
    size = 1.2
  ) +
  # Quarter boundaries (vertical lines)
  geom_vline(
    xintercept = c(3.5, 6.5, 9.5),
    color = "gray60",
    linetype = "solid",
    alpha = 0.5,
    size = 1
  ) +
  # Trend line (diagonal)
  geom_abline(
    slope = 1.5,
    intercept = 45,
    color = "#9932CC",
    linetype = "longdash",
    size = 1.5
  ) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  ggtitle("Sales Performance with Multiple Reference Lines") +
  xlab("Month") +
  ylab("Sales (Units)") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object


####################################################
## Reference lines based on calculated statistics ##
####################################################

data(iris)

# Calculate means for reference lines
mean_petal_length <- mean(iris$Petal.Length)
mean_sepal_length <- mean(iris$Sepal.Length)

# Calculate regression line coefficients[5]
lm_model <- lm(Petal.Length ~ Sepal.Length, data = iris)
slope_val <- coef(lm_model)[2]
intercept_val <- coef(lm_model)[1]

ggplot_object <- ggplot(
  data = iris,
  mapping = aes(x = Sepal.Length, y = Petal.Length, color = Species)
)

ggplot_object <- ggplot_object +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  # Mean petal length (horizontal line)
  geom_hline(
    yintercept = mean_petal_length,
    color = "#FF0000",
    linetype = "dashed",
    size = 1.5
  ) +
  # Mean sepal length (vertical line)
  geom_vline(
    xintercept = mean_sepal_length,
    color = "#00AA00", 
    linetype = "dashed",
    size = 1.5
  ) +
  # Regression line (diagonal)
  geom_abline(
    slope = slope_val,
    intercept = intercept_val,
    color = "#000000",
    linetype = "solid",
    size = 2
  ) +
  # Identity line (1:1 ratio)
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "#9932CC",
    linetype = "dotted",
    size = 1.5
  ) +
  scale_color_brewer(palette = "Set1", name = "Species") +
  ggtitle("Iris Dataset with Statistical Reference Lines") +
  xlab("Sepal Length (cm)") +
  ylab("Petal Length (cm)") +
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


######################################################
## Business performance zones using reference lines ##
######################################################

# Create quarterly revenue data
revenue_data <- data.frame(
  quarter = 1:8,
  revenue = c(2.1, 2.8, 2.4, 3.2, 3.5, 3.1, 3.8, 4.2),
  quarter_label = paste0("Q", rep(1:4, 2), "\n", rep(c("2023", "2024"), each = 4))
)

ggplot_object <- ggplot(
  data = revenue_data,
  mapping = aes(x = quarter, y = revenue)
)

ggplot_object <- ggplot_object +
  # Revenue bars
  geom_col(
    fill = "#41b6c4",
    alpha = 0.8,
    width = 0.7
  ) +
  # Performance zone boundaries
  geom_hline(
    yintercept = c(2.5, 3.0, 3.5),
    color = c("#FF6B6B", "#FFA500", "#00AA00"),
    linetype = c("solid", "dashed", "dotted"),
    size = c(2, 1.5, 1.5)
  ) +
  # Year boundary
  geom_vline(
    xintercept = 4.5,
    color = "black",
    linetype = "solid",
    size = 2,
    alpha = 0.7
  ) +
  # Growth trend line
  geom_abline(
    slope = 0.25,
    intercept = 1.9,
    color = "#9932CC",
    linetype = "longdash",
    size = 1.5
  ) +
  # Add performance zone labels
  annotate("text", x = 8.2, y = 2.5, label = "Minimum Target", 
           color = "#FF6B6B", fontface = "bold", hjust = 0) +
  annotate("text", x = 8.2, y = 3.0, label = "Good Performance", 
           color = "#FFA500", fontface = "bold", hjust = 0) +
  annotate("text", x = 8.2, y = 3.5, label = "Excellent", 
           color = "#00AA00", fontface = "bold", hjust = 0) +
  
  scale_x_continuous(breaks = 1:8, labels = revenue_data$quarter_label) +
  scale_y_continuous(limits = c(0, 4.5), labels = scales::dollar_format(suffix = "M")) +
  ggtitle("Quarterly Revenue with Performance Zones") +
  xlab("Quarter") +
  ylab("Revenue") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object
