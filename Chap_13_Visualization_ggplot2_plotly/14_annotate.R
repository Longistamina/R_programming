# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

data(iris)

###########################
## Basic text annotation ##
###########################

ggplot_object <- ggplot(
  data = iris,
  mapping = aes(x = Sepal.Length, y = Petal.Length, color = Species)
)

ggplot_object <- ggplot_object +
  geom_point(size = 3, alpha = 0.8) +
  annotate(
    geom = "text", # Type of annotation
    x = 6.5, y = 5.5, # Position coordinates
    label = "Interesting\nOutlier Group", # Text content
    size = 5,
    fontface = "bold",
    color = "#123e96"
  ) +
  scale_color_brewer(palette = "Set1", name = "Species") +
  ggtitle("Iris Dataset with Text Annotation") +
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


#####################################################
## Multiple annotation types: shapes, arrows, text ##
#####################################################

# Create sample sales data
sales_data <- data.frame(
  month = 1:12,
  sales = c(450, 520, 480, 600, 750, 890, 920, 880, 720, 650, 580, 850),
  month_name = month.abb
)

ggplot_object <- ggplot(
  data = sales_data,
  mapping = aes(x = month, y = sales)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_line(color = "#253494", size = 2, alpha = 0.8) +
  geom_point(color = "#41b6c4", size = 4, alpha = 0.9) +
  
  # Highlight peak sales period with rectangle
  annotate(
    geom = "rect", # Rectangle annotation
    xmin = 6, xmax = 8, # X boundaries
    ymin = 800, ymax = 950, # Y boundaries
    alpha = 0.3,
    fill = "#FF6B6B"
  ) +
  
  # Add arrow pointing to peak
  annotate(
    geom = "segment", # Arrow/line annotation
    x = 5, y = 1000, # Start point
    xend = 7, yend = 920, # End point
    arrow = arrow(length = unit(0.3, "cm")), # Arrow properties
    color = "#FF6B6B",
    size = 1.5
  ) +
  
  # Add explanatory text
  annotate(
    geom = "text",
    x = 4, y = 1000,
    label = "Peak Sales\nSummer Period",
    size = 5,
    fontface = "bold",
    color = "#FF6B6B"
  ) +
  
  # Add curve annotation for low period
  annotate(
    geom = "curve", # Curved line annotation
    x = 2, y = 400, # Start point
    xend = 3, yend = 480, # End point
    curvature = 0.3, # Curve amount
    arrow = arrow(length = unit(0.2, "cm")),
    color = "#4ECDC4",
    size = 1.2
  ) +
  
  annotate(
    geom = "text",
    x = 1.5, y = 380,
    label = "Slow Start",
    size = 4,
    fontface = "bold",
    color = "#4ECDC4"
  ) +
  
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  ggtitle("Monthly Sales with Annotated Key Events") +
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


##############################################
## Annotations with statistical information ##
##############################################

data(mtcars)

# Calculate correlation
cor_value <- round(cor(mtcars$wt, mtcars$mpg), 3)
r_squared <- round(cor_value^2, 3)

ggplot_object <- ggplot(
  data = mtcars,
  mapping = aes(x = wt, y = mpg)
)

ggplot_object <- ggplot_object +
  geom_point(
    size = 4,
    alpha = 0.7,
    color = "#253494"
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#41b6c4",
    fill = "#41b6c4",
    alpha = 0.3
  ) +
  
  # Add regression equation and R-squared
  annotate(
    geom = "text",
    x = 4.5, y = 30,
    label = paste0("R² = ", r_squared, "\nr = ", cor_value),
    size = 6,
    fontface = "bold",
    color = "#123e96",
    hjust = 0
  ) +
  
  # Highlight outlier
  annotate(
    geom = "point",
    x = 5.424, y = 10.4, # Toyota Corolla coordinates
    size = 6,
    shape = 1, # Circle outline
    color = "#FF0000",
    stroke = 2
  ) +
  
  annotate(
    geom = "text",
    x = 5.424, y = 8,
    label = "Potential\nOutlier",
    size = 4,
    fontface = "bold",
    color = "#FF0000",
    hjust = 0.5
  ) +
  
  # Add trend interpretation
  annotate(
    geom = "text",
    x = 2, y = 15,
    label = "Strong Negative\nCorrelation",
    size = 5,
    fontface = "bold.italic",
    color = "#2E8B57"
  ) +
  
  ggtitle("Car Weight vs MPG with Statistical Annotations") +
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


#################################################
## Business performance chart with annotations ##
#################################################

# Create quarterly business data
quarterly_data <- data.frame(
  quarter = c("Q1", "Q2", "Q3", "Q4"),
  revenue = c(2.1, 2.8, 2.4, 3.2),
  target = c(2.5, 2.5, 2.5, 2.5),
  quarter_num = 1:4
)

ggplot_object <- ggplot(
  data = quarterly_data,
  mapping = aes(x = quarter_num)
)

ggplot_object <- ggplot_object +
  # Revenue bars
  geom_col(
    aes(y = revenue),
    fill = "#41b6c4",
    alpha = 0.8,
    width = 0.6
  ) +
  
  # Target line
  geom_hline(
    aes(yintercept = 2.5),
    color = "#FF0000",
    size = 2,
    linetype = "dashed"
  ) +
  
  # Annotate target line
  annotate(
    geom = "text",
    x = 4.3, y = 2.5,
    label = "Target: $2.5M",
    size = 4,
    fontface = "bold",
    color = "#FF0000",
    hjust = 0
  ) +
  
  # Highlight underperforming quarters
  annotate(
    geom = "rect",
    xmin = 0.7, xmax = 1.3,
    ymin = 0, ymax = 2.1,
    alpha = 0.2,
    fill = "#FF6B6B"
  ) +
  
  annotate(
    geom = "rect",
    xmin = 2.7, xmax = 3.3,
    ymin = 0, ymax = 2.4,
    alpha = 0.2,
    fill = "#FF6B6B"
  ) +
  
  # Success callout for Q4
  annotate(
    geom = "segment",
    x = 3.5, y = 3.5,
    xend = 4, yend = 3.2,
    arrow = arrow(length = unit(0.2, "cm")),
    color = "#00AA00",
    size = 1.5
  ) +
  
  annotate(
    geom = "text",
    x = 3.2, y = 3.6,
    label = "Exceeded Target\n+28% Growth!",
    size = 4.5,
    fontface = "bold",
    color = "#00AA00"
  ) +
  
  # Add performance indicators
  annotate(
    geom = "text",
    x = 1, y = 1.5,
    label = "↓ 16%",
    size = 5,
    fontface = "bold",
    color = "#FF0000"
  ) +
  
  annotate(
    geom = "text",
    x = 3, y = 1.7,
    label = "↓ 4%",
    size = 5,
    fontface = "bold",
    color = "#FF6B6B"
  ) +
  
  scale_x_continuous(breaks = 1:4, labels = quarterly_data$quarter) +
  scale_y_continuous(limits = c(0, 4), labels = scales::dollar_format(suffix = "M")) +
  ggtitle("Quarterly Revenue Performance with Targets") +
  xlab("Quarter") +
  ylab("Revenue") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object