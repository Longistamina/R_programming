# conda install -c conda-forge r-plotly
# install.packages("plotly")

# plotly has ggplotly() function helps convert a static plot drawn by ggplot into a plotly interactive plot

library(tidyverse)
library(ggthemes)
library(plotly)


#---------------------------------------------------------------#
#----------------- Example with Density plot -------------------#
#---------------------------------------------------------------#

############################
## Create a ggplot object ##
############################

data(chickwts)

ggplot_density <- ggplot(data = chickwts) +
    geom_density(
        aes(
            x = weight, 
            fill = factor(feed),  # Different groups will have different area-under-curve colors
            color = factor(feed)  # Different groups will have different line colors
        ), 
        alpha = 0.1, lwd = 2
    ) + 
    scale_fill_brewer(palette = "Dark2", name = "Type of food") +
    scale_color_brewer(palette = "Dark2", name = "Type of food") +
    theme(
        legend.position = "right", # can set legend.postion = "none" to remove legend from the plot
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

####################################################
## Use ggplotly() to display ggplot object output ##
####################################################
options(browser = "xdg-open") # For Linux
ggplotly(ggplot_density)

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#---------------------------------------------------------------#
#----------------- Example with Scatter plot -------------------#
#---------------------------------------------------------------#

############################
## Create a ggplot object ##
############################

data(mtcars)

ggplot_scatter <- ggplot(
    data = mtcars,
    mapping = aes(
        x = hp,
        y = mpg,
        fill = factor(carb)
    )
)

ggplot_scatter <- ggplot_scatter +
    theme_solarized(base_size = 14) +
    geom_point(size = 5, shape = 21, stroke = 1.5) +
    scale_fill_brewer(palette = "Dark2", name = "Carburetors") +
    scale_x_continuous(limits = c(0, 350), breaks = seq(0, 350, 50)) +
    xlab("No. Horse Powers") +
    ylab("Miles per Gallon") +
    ggtitle("Impact of HP on MPG") +
    theme(
        legend.position = "right", # can set legend.postion = "none" to remove legend from the plot
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

####################################################
## Use ggplotly() to display ggplot object output ##
####################################################
options(browser = "xdg-open") # For Linux
ggplotly(ggplot_scatter)

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#------------------------------------------------------------#
#----------------- Example with Line plot -------------------#
#------------------------------------------------------------#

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

############################
## Create a ggplot object ##
############################

ggplot_line <- ggplot(
  data = grouped_data,
  mapping = aes(
    x = time_point,
    y = avg_measurement,
    group = species,
    color = species,
    linetype = species # Different line types for each species
  )
)

ggplot_line <- ggplot_line +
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

####################################################
## Use ggplotly() to display ggplot object output ##
####################################################
options(browser = "xdg-open") # For Linux
ggplotly(ggplot_line)

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-------------------------------------------------------------------------#
#----------------- Example with Violin-Box-Jitter plot -------------------#
#-------------------------------------------------------------------------#

############################
## Create a ggplot object ##
############################

data(iris)

ggplot_violin <- ggplot(
  data = iris,
  mapping = aes(
    x = factor(Species), # categorical variable
    y = Petal.Length, # quantitative variable
    fill = factor(Species)
  )
)

ggplot_violin <- ggplot_violin +
  theme_gray(base_size = 16) +
  geom_violin(trim = FALSE, color = "black", alpha = 0.7) + # Add violin plot first
  geom_boxplot(notch = T, width = 0.1, fill = "white", alpha = 0.8) + # Small boxplot for reference
  geom_jitter(width = 0.2, alpha = 0.3, size = 1.5) + # Add jittered points
  scale_fill_brewer(palette = "Set1", name = "Species") +
  ggtitle("Violin Plot with Data Points: Iris Petal-Length ~ Species") +
  xlab("Species") +
  ylab("Petal Length") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

####################################################
## Use ggplotly() to display ggplot object output ##
####################################################
options(browser = "xdg-open") # For Linux
ggplotly(ggplot_violin)

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")

