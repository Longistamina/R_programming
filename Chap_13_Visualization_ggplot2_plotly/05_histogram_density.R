# https://colorbrewer2.org/#

library(ggplot2)
library(ggthemes)

data(iris)

##########################################
## draw histogram with geom_histogram() ##
##########################################

## Create a ggplot object with mapping data
ggplot_object <- ggplot(
    data = iris,
    mapping = aes(x = Petal.Length)
)

## Add geom_histogram()
ggplot_object <- ggplot_object +
    theme_solarized_2(base_size = 14) +
    geom_histogram(
        bins = 10,
        fill = "#7fcdbb", # internal color of the bins
        col = "#2c7fb8",  # border color of the bins
        lwd = 1.5           # thickness of the border line
    ) +
    ggtitle("Histogram of Iris Petal Length") +
    theme(
        plot.title = element_text(color = "#631296", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplot_object


#############################################
## geom_histogram() with density on y-axis ##
#############################################

## Create a ggplot object with mapping data
ggplot_object <- ggplot(
    data = iris,
    mapping = aes(x = Petal.Length)
)

## Add geom_histogram()
ggplot_object <- ggplot_object +
    theme_solarized_2(base_size = 14) +
    geom_histogram(
        aes(y = ..density..), # This will make y-axis show density instead of frequency (or count)
        bins = 10,
        fill = "#7fcdbb", # internal color of the bins
        col = "#2c7fb8",  # border color of the bins
        lwd = 1.5           # thickness of the border line    # border color of the bins
    ) +
    ggtitle("Density of Iris Petal Length") +
    theme(
        plot.title = element_text(color = "#631296", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplot_object


######################################
## draw density with geom_density() ##
######################################

## Create a ggplot object with mapping data
ggplot_object <- ggplot(
    data = iris,
    mapping = aes(x = Petal.Length)
)

## Add geom_density()
ggplot_object <- ggplot_object +
    theme_solarized_2(base_size = 14) +
    geom_density(
        fill = "#bcbddc",  # The color of the area-under-cruve
        color = "#756bb1", # The color of the border curve
        alpha = 0.5,         # Opacity of the area-under-curve (the higeher the denser)
        lwd = 1.5            # Thickness of density line
    ) +
    ggtitle("Histogram of Iris Petal Length") +
    theme(
        plot.title = element_text(color = "#631296", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplot_object


#########################################
## draw many overlapped geom_density() ##
#########################################

data(chickwts)

ggplot(data = chickwts) +
    geom_density(
        aes(
            x = weight, 
            fill = factor(feed),  # Different groups will have different area-under-curve colors
            color = factor(feed)  # Different groups will have different line colors
        ), 
        alpha = 0.1, lwd = 1.5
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

    
#################################################
## combine geom_histogram() and geom_density() ##
#################################################

## Create a ggplot object with mapping data
ggplot_object <- ggplot(
    data = iris,
    mapping = aes(x = Petal.Length)
)

## Add geom_histogram() then geom_density() to draw both on the same plot
ggplot_object <- ggplot_object +
    theme_solarized_2(base_size = 14) +
    geom_histogram(aes(y = ..density..), bins = 10, fill = "#2c7fb8", col = "black") + # add histogram first
    geom_density(color = "red", lwd = 1.5) +
    ggtitle("Histogram of Iris Petal Length") +
    theme(    
        plot.title = element_text(color = "#631296", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplot_object


#######################################################################################################
## set aes(fill = categ_variable, color = categ_variable) to split and draw data on different groups ##
#######################################################################################################

## Create a ggplot object with mapping data
ggplot_object <- ggplot(
    data = iris,
    mapping = aes(
        x = Petal.Length,
        fill = Species,
        color = Species
    )
)

## Add geom_histogram() then geom_density() to draw both on the same plot
ggplot_object <- ggplot_object +
    theme_solarized_2(base_size = 14) +
    geom_histogram(aes(y = ..density..), color = "black", alpha = 0.6) + # add histogram first
    geom_density(lwd = 1.5, alpha = 0.3) +
    ggtitle("Histogram of Iris Petal Length") +
    theme(
        plot.title = element_text(color = "#631296", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplot_object
