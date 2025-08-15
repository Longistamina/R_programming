# https://colorbrewer2.org/#

# A violin plot is a data visualization that combines features of box plots and density plots 
# => to show the distribution of data across different categories.

library(tidyverse)
library(ggthemes)

data(iris)

########################
## Single violin plot ##
########################

# For a single violin plot, we need a categorical variable, so we'll use all species together
ggplot_object <- ggplot(
  data = iris,
  mapping = aes(x = "All_Species", y = Petal.Length)
)

ggplot_object <- ggplot_object +
  geom_violin(
    trim = FALSE, # Don't trim the ends of the violin
    fill = "#41b6c4", # Internal color of the violin
    color = "#253494", # Border color of the violin
    alpha = 0.7
  ) +
  geom_boxplot(notch = T, width = 0.1, fill = "white", alpha = 0.8) + # Add small notched boxplot inside
  ggtitle("Violin Plot of Iris Petal Length") +
  xlab("") +
  ylab("Petal Length") +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold")
  )

ggplot_object


#######################################################
## Multiple violin plots: Quantitative ~ Categorical ##
#######################################################

ggplot_object <- ggplot(
  data = iris,
  mapping = aes(
    x = factor(Species), # categorical variable
    y = Petal.Length, # quantitative variable
    fill = factor(Species)
  )
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_violin(
    trim = FALSE,
    color = "black",
    alpha = 0.9 # Opacity
  ) +
  geom_boxplot(notch = T, width = 0.1, fill = "white", alpha = 0.8) + # Add small notched boxplot inside
  scale_fill_brewer(palette = "Set1", name = "Species") +
  ggtitle("Violin Plot Iris Petal-Length ~ Species") +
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

ggplot_object


########################################################
## Draw Violin plot and Scatter (geom_jitter) overlap ##
########################################################

ggplot_object <- ggplot(
  data = iris,
  mapping = aes(
    x = factor(Species), # categorical variable
    y = Petal.Length, # quantitative variable
    fill = factor(Species)
  )
)

ggplot_object <- ggplot_object +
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

ggplot_object
