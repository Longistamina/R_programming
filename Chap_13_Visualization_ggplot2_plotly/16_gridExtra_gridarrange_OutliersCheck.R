# https://colorbrewer2.org/#

# install.packaged("gridExtra")
# conda install -c conda-forge r-gridextra

library(tidyverse)
library(ggthemes)
library(gridExtra)
library(grid) # <- ADD THIS LINE to fix textGrob error


###################################
## Multiple plots with gridExtra ##
###################################

# Create different types of plots
data(mtcars)
data(iris)

# Plot 1: Scatter plot
plot1 <- ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point(color = "#253494", size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "#41b6c4", se = FALSE) +
  ggtitle("Weight vs MPG") +
  theme(
    plot.title = element_text(color = "#123e96", size = 16, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold")
  )

# Plot 2: Box plot
plot2 <- ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_brewer(palette = "Set1") +
  ggtitle("Sepal Length by Species") +
  theme(
    plot.title = element_text(color = "#123e96", size = 16, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold"),
    legend.position = "none"
  )

# Plot 3: Histogram
plot3 <- ggplot(mtcars, aes(x = hp)) +
  geom_histogram(fill = "#41b6c4", color = "white", bins = 10, alpha = 0.8) +
  ggtitle("Horsepower Distribution") +
  theme(
    plot.title = element_text(color = "#123e96", size = 16, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold")
  )

# Plot 4: Bar chart
cyl_counts <- mtcars %>% count(cyl)
plot4 <- ggplot(cyl_counts, aes(x = factor(cyl), y = n)) +
  geom_col(fill = "#253494", alpha = 0.8) +
  ggtitle("Cars by Cylinder Count") +
  xlab("Cylinders") + ylab("Count") +
  theme(
    plot.title = element_text(color = "#123e96", size = 16, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold")
  )

# Arrange plots in a 2x2 grid
grid.arrange(
  plot1, plot2, plot3, plot4, 
  ncol = 2, nrow = 2,
  top = textGrob(
    "Multiple Plot Dashboard", 
    gp = gpar(fontsize = 20, font = 2, col = "#123e96")
  )
)


######################################################
## Apply For loop to add multiple plots into a list ##
######################################################

# Read the data
df_phone_price <- read_csv("Chap_13_Visualization_ggplot2_plotly/data_chap_13/MobilePhone_Pricing.csv")

# Convert categorical variables into factor-type
df_phone_price <- df_phone_price %>%
    mutate(
        across(
            `three_g` | `four_g` | `dual_sim` | `touch_screen` | `wifi` | `blue` | `price_range`,
            ~as.factor(.)
        )
    )

num_vars_count <- ncol(select_if(df_phone_price, is.numeric))
num_vars_name <- colnames(select_if(df_phone_price, is.numeric))

color_palette <- brewer.pal(8, "Dark2")

multi_box <- list()

for (var_index in 1:num_vars_count){
    color_index <- ((var_index - 1) %% length(color_palette)) + 1 # This will prevent the color_index from exceeding the number of colors in the palette
    var_name <- num_vars_name[var_index]

    single_box <- ggplot(data = df_phone_price) +
    geom_boxplot(
        aes(y = .data[[var_name]]),
        fill = color_palette[color_index]
    ) +
    ylab("") + 
    scale_x_discrete(name = var_name, limits = NULL) +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
    )

    multi_box[[var_name]] <- single_box
}

grid.arrange(
    grobs = multi_box,
    ncol = 3, nrow = if_else(num_vars_count%%3 == 0, num_vars_count%/%3, num_vars_count%/%3 + 1),
    top = textGrob("Multiple Plot Dashboard", 
    gp = gpar(fontsize = 20, font = 2, col = "#123e96", face = "bold"))
)


#############################################
## Custom layout with different plot sizes ##
#############################################

# Create sales data
sales_monthly <- data.frame(
  month = 1:12,
  sales = c(450, 520, 480, 600, 750, 890, 920, 880, 720, 650, 580, 850),
  profit = c(90, 104, 96, 120, 150, 178, 184, 176, 144, 130, 116, 170)
)

# Main plot: Monthly sales trend
main_plot <- ggplot(sales_monthly, aes(x = month, y = sales)) +
  geom_line(color = "#253494", size = 2) +
  geom_point(color = "#41b6c4", size = 4) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  ggtitle("Monthly Sales Performance") +
  xlab("Month") + ylab("Sales (Units)") +
  theme(
    plot.title = element_text(color = "#123e96", size = 18, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 12, face = "bold")
  )

# Side plot: Profit distribution
profit_hist <- ggplot(sales_monthly, aes(x = profit)) +
  geom_histogram(fill = "#41b6c4", color = "white", bins = 8, alpha = 0.8) +
  ggtitle("Profit Distribution") +
  xlab("Profit") + ylab("Frequency") +
  theme(
    plot.title = element_text(color = "#123e96", size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold")
  )

# Bottom plot: Sales vs Profit correlation
correlation_plot <- ggplot(sales_monthly, aes(x = sales, y = profit)) +
  geom_point(color = "#253494", size = 3) +
  geom_smooth(method = "lm", color = "#41b6c4", se = FALSE) +
  ggtitle("Sales vs Profit Correlation") +
  theme(
    plot.title = element_text(color = "#123e96", size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, face = "bold")
  )

# Arrange with custom layout[1]
grid.arrange(
  main_plot, profit_hist, correlation_plot,
  layout_matrix = rbind(c(1, 2), c(3, 3)), # Custom layout matrix
  widths = c(3, 1), # Different column widths
  heights = c(2, 1), # Different row heights
  top = textGrob(
    "Sales Analysis Dashboard", 
    gp = gpar(fontsize = 22, font = 2, col = "#123e96")
  )
)

# main_plot will be at position 1 of the matrix
# profit_hist will be at position 2 of the matrix
# correltion_plot will take both position 3 and 4 of the matrix (set both as c(3, 3))