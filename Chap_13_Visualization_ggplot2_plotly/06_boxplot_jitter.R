# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

data(iris)


####################
## Single boxplot ##
####################

ggplot_object <- ggplot(
    data = iris,
    mapping = aes(x = Petal.Length, y = "All_Species")
)

ggplot_object <- ggplot_object +
    geom_boxplot(
        notch = TRUE, # Set this to draw notched boxplot
        fill = "#41b6c4", # Internal color of the box
        color = "#253494", # Border color of the box
        width = 0.5 # Adjust the width of boxplot
    ) +
    ggtitle("Notched Boxplot of Iris Petal Length") +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
    )

ggplot_object


####################################################
## Multiple boxplots: Quantitative ~ Categorical  ##
####################################################

ggplot_object <- ggplot(
    data = iris,
    mapping = aes(
        x = factor(Species), # categorical variable
        y = Petal.Length,    # quantitative variable
        fill = factor(Species)
    )
)

ggplot_object <- ggplot_object +
    theme_gray(base_size = 16) +
    geom_boxplot(
        notch = T,
        color = "black",
        alpha = 0.9, # Opacity
    ) +
    scale_fill_brewer(palette = "Set1", name = "Species") +
    ggtitle("Notched Boxplot Iris Petal-Length ~ Species") +
    xlab("Species") +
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
## Draw Boxplot and Scatter (geom_jitter) overlap  ##
#####################################################

ggplot_object <- ggplot(
    data = iris,
    mapping = aes(
        x = factor(Species), # categorical variable
        y = Petal.Length,    # quantitative variable
        fill = factor(Species)
    )
)

ggplot_object <- ggplot_object +
    theme_gray(base_size = 16) +
    geom_boxplot(notch = T, color = "black", alpha = 0.9) +
    geom_jitter(fill = "black", alpha = 0.3) + # MUST use geom_jitter() to add scatter plot
    scale_fill_brewer(palette = "Set1", name = "Species") +
    ggtitle("Notched Boxplot Iris Petal-Length ~ Species") +
    xlab("Species") +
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


## NOTE ##
# Here, when we want to overlap boxplot and scatter, MUST use geom_jitter() to draw the scatter (not geom_point())
# We should also set alpha of the jitter < 0.3 to distinguish with the outlier points drawn by boxplot