# https://colorbrewer2.org/#

library(tidyverse)

data(mtcars)

head(mtcars)
#                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
# Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
# Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
# Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
# Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
# Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
# Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1

####################################
## Step 1: Create a ggplot object ##
####################################

ggplot_object <- ggplot(
    data = mtcars,
    mapping = aes(
        x = hp,
        y = mpg,
        fill = factor(carb),  # fill: control the interior color of geometric objects (geom_area, geom_bar, ...)
        color = factor(carb), # color: control the line or border color of geometric objects (color of geom_line and geom_point)
        lwd = 2
    )
)
## setting "fill = carb" and "color = carb" will help grouping data using "carb" with different colors

# If run this below command now, it will display a blank grid created by the ggplot_object not having any plot or chart yet
ggplot_object


##########################################
## Step 2: Choose a theme with ggthemes ##
##########################################

# install.packages("ggthemes")
# conda install -c conda-forge r-ggthemes

# https://yutannihilation.github.io/allYourFigureAreBelongToUs/ggthemes/

library(ggthemes)

# theme_classic(base_size = 14)
# theme_bw() - black and white
# theme_economist() - Journalist theme (blue background)
# theme_wsj() - Wall Street Journal theme
# theme_solarized() - ggplot color themes based on the Solarized palette

# Example: add solarized theme to ggplot_object
ggplot_object <- ggplot_object + theme_solarized(base_size = 14)

# Display output (still a blank grid with new theme without any plot or chart)
ggplot_object


###############################################################
## Step 3: Add a geometric plot to the existed ggplot object ##
###############################################################

# add scatterplot to the ggplot_object using geom_point()
ggplot_object <- ggplot_object + 
    geom_point(
        size = 4,     # set the size of points = 4
        shape = 21,   # This 21th point shape allows both fill color and border color coexist
        stroke = 1.5, # Thickness of the point border
    ) 

# Now display the output and we will see a scatter plot drawn by ggplot2 with chosen theme_solarized
ggplot_object


## REMEMBER: to adjust color of the geom_point(), use parameter "color" (not "fill")


################################################################################
## (OPTIONAL) Step 4: setting custom color palettes (for Multiple Categories) ##
################################################################################

## This step is OPTIONAL
## Should be used when your data involve one or many categorical variables

## scale_fill_ .... to control internal color
## scale_color_ ... to control the border color

# use scale_fill_manual() and scale_color_manual() to set color palettes manually
ggplot_object <- ggplot_object + 
    scale_fill_manual(
        values = c("red", "blue", "green"), # colors to use
        name = "Carburetors"                      # name of the legend box (legend.title)
    ) +
    scale_color_manual(values = c("red", "blue", "green"), name = "Carburetors")
## https://colorbrewer2.org
## check this site for good color palettes

# or use scale_fill_brewer() to use existed ColorBrewer palettes
ggplot_object <- ggplot_object +
    scale_fill_brewer(
        palette = "Dark2",    # brewer palette set to use
        name = "Carburetors"  # name of the legend box (legend.title)
    ) +
    scale_color_brewer(palette = "Dark2", name = "Carburetors")
# library(RColorBrewer)
# display.brewer.all() # display all brewer sets


### NOTE ###

# If in the mapping with aes() you use both "fill = category" and "color = category"
# Then at this step, must do both scale_fill_ and scale_color_ and give them the same "name"
# => This will avoid showing 2 different legends

# However, if in the mapping with aes(), you only set "fill = category"
# Then at this step, only need to set scale_fill_...(..., name = "legend_name")

# Vice versa, if in the mapping with aes(), you only set "color = category"
# Then at this step, only need to set scale_color_...(..., name = "legend_name")


######################################################################
## Step 5: Customize the scale and tick values of x-axis and y-axis ##
######################################################################

# If the x-axis or y-axis are CATEGORICAL variables
## scale_x_discrete(name = "name_of_axis", limits = c("category_1", "category_2", "category_3", ....))
## scale_y_discrete(name = "name_of_axis", limits = c("category_1", "category_2", "category_3", ....))

# If the x-axis or y-axis are CONTINUOS variables
## scale_x_continuos(name = "name_of_axis", limits = c(lower_limit, upper_limit), breaks = seq(from, to, step))
## scale_y_continuos(name = "name_of_axis", limits = c(lower_limit, upper_limit), breaks = c(num_value_1, num_value_2, ...))

# Example
ggplot_object <- ggplot_object + scale_x_continuous(
    name = "HP",
    limits = c(0, 350),
    breaks = seq(0, 350, 50)
)

# Display output
ggplot_object


#####################################################
## Step 6: Customize xlabel, ylabel and plot title ##
#####################################################

ggplot_object <- ggplot_object +
    xlab("HP") +
    ylab("MPG") +
    ggtitle("MPG ~ HP scatterplot") +
    theme(plot.title = element_text(hjust = 0.5)) # make the ggtitle display at the center
# hjust = 0:    left margin
# hjust = 0.5:  center
# hjust = 1:    right margin

# Display output
ggplot_object


##################################################
## Step 7: customize other things using theme() ##
##################################################

ggplot_object <- ggplot_object +
    theme(
        legend.position = "right",
        plot.title = element_text(color = "red", size = 16, face = "bold", hjust = 0.5), # customize plot title
        axis.text.x = element_text(face = "bold", color = "brown", angle = 45), # customize x-tick values' text
        axis.text.y = element_text(face = "bold", color = "brown"),             # customize y-tick values' text
        axis.title.x = element_text(margin = margin(t = 15)),  # customize x-label, margin(t = 15) to increase distance from xlab to x-axis
        axis.title.y = element_text(margin = margin(t = 15)),  # customize y-label, margin(r = 15) to increase distance from ylab to y-axis
        legend.title = element_text(size = 16, face = "bold"), # customize the legend title (label)
        legend.text = element_text(size = 14, face = "bold")   # customize the legend contents
    )
# hjust = 0:    left margin
# hjust = 0.5:  center
# hjust = 1:    right margin

# Display output
ggplot_object


####################################################
############# LET'S COMBINE EVERYTHING #############
####################################################

library(tidyverse)
library(ggthemes)

data(mtcars)

ggplot_object_2 <- ggplot(
    data = mtcars,
    mapping = aes(
        x = hp,
        y = mpg,
        fill = factor(carb)
    )
)

ggplot_object_2 <- ggplot_object_2 +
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

# Display output
ggplot_object_2