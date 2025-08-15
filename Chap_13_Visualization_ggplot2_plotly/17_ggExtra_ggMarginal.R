# https://colorbrewer2.org/#

# install.packages("ggExtra")
# conda install -c conda-forge r-ggExtra


#############################################
## Step 1: create an initial ggplot object ##
#############################################

library(tidyverse)
library(ggthemes)

data(mtcars)

ggplot_object <- ggplot(
    data = mtcars,
    mapping = aes(
        x = hp,
        y = mpg,
        fill = factor(carb)
    )
)

ggplot_object <- ggplot_object +
    theme_solarized(base_size = 14) +
    geom_point(size = 5, shape = 21, stroke = 1.5) +
    scale_fill_brewer(palette = "Dark2", name = "Carburetors") +
    scale_x_continuous(limits = c(0, 350), breaks = seq(0, 350, 50)) +
    xlab("No. Horse Powers") +
    ylab("Miles per Gallon") +
    ggtitle("Impact of HP on MPG") +
    theme(
        legend.position = "right",
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

# Display output
ggplot_object


#####################################################
## Step 2: add marginal graph to x-axis and y-axis ##
#####################################################

## use ggMarginal() from ggExtra to add marginal graph

## type = One of: [density, histogram, boxplot, violin, densigram] 
##                (a "densigram" is when a density plot is overlaid on a histogram)

# margins = Along which margins to show the plots. One of: c("both, "x", "y")

library("ggExtra")

## Add marginal histogram
ggMarginal(
    p = ggplot_object,
    type = "histogram", 
    fill = "#3a288c", # Internal color of the marginal graph
    col = "black",    # Border color of the marginal graph
    bins = 20,
    margins = "both"
)


## Add marginal density
ggMarginal(
    p = ggplot_object, 
    type = "density", 
    fill = "#3a288c", # Internal color of the marginal graph
    col = "black",      # Border color of the marginal graph
    margins = "both"
)


## Add marginal boxplot
ggMarginal(
    p = ggplot_object, 
    type = "boxplot", 
    fill = "#3a288c", # Internal color of the marginal graph
    col = "black",      # Border color of the marginal graph
    margins = "both"
)