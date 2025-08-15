# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

#----------------------------------------------------#
#----------------- geom_bar() -----------------------#
#----------------------------------------------------#

# Barplot is useful for visualizing categorical variables
# geom_bar() creates bar charts showing counts or sums per category

data(mtcars)
print(mtcars$cyl)
# [1] 6 6 4 6 8 6 8 4 4 6 6 8 8 8 8 8 8 4 4 4 4 8 8 8 8 4 4 4 8 6 8 4

####################
## Normal barplot ##
####################

ggplot_object <- ggplot(
    data = mtcars, 
    mapping = aes(x = factor(cyl))
)

ggplot_object <- ggplot_object +
    theme_bw(base_size = 14) +
    geom_bar(
        color = "#006837", # Border color
        fill = "#78c679",  # Internal color
        alpha = 0.5,       # Opacity
        lwd = 1            # Width of border
    ) +
    ggtitle("Barplot of Cylinder") +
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


################################################################################################
## Stacked barplot to visualize 2 categorical variables (categ-categ bivariate visualization) ##
################################################################################################

data(mtcars)

head(mtcars %>% select(gear, cyl))
#                   gear cyl
# Mazda RX4            4   6
# Mazda RX4 Wag        4   6
# Datsun 710           4   4
# Hornet 4 Drive       3   6
# Hornet Sportabout    3   8
# Valiant              3   6


ggplot_object <- ggplot(
    data = mtcars,
    mapping = aes(
        x = factor(gear),   # first categorical variable
        fill = factor(cyl)  # second categorical variable
    )
)

ggplot_object <- ggplot_object +
    theme_solarized(base_size = 14) +
    geom_bar(
        alpha = 0.8,
        color = "black" # set border color
    ) +
    scale_fill_brewer(palette = "Dark2", name = "Cyclinder") +
    ggtitle("Stacked Barplot of Gear ~ Cylinder") +
    xlab("Gear") +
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


##############################################
## Side-by-side barplot (or dodged barplot) ##
##############################################

## dependent_variable ~ (categ_1 * categ_2)

## Data preparation ##
cholesterol <- read.csv(
    "7.R_Rstudio/Chap_13_visualization_ggplot2_plotly/data_chap_13/chol.txt",
    sep = " "
)

head(cholesterol)
#   AGE HEIGHT WEIGHT CHOL  SMOKE BLOOD  MORT
# 1  20    176     77  195 nonsmo     b alive
# 2  53    167     56  250 sigare     o  dead
# 3  44    170     80  304 sigare     a  dead
# 4  37    173     89  178 nonsmo     o alive

blood_smoke_alive <- cholesterol %>%
    select(SMOKE, BLOOD, MORT) %>%
    filter(MORT == "alive") %>%
    group_by(`BLOOD`, `SMOKE`) %>%
    summarise(alive_count = n())

print(blood_smoke_alive)
#    BLOOD SMOKE  alive_count
#    <chr> <chr>        <int>
#  1 a     nonsmo          16
#  2 a     pipe            17
#  3 a     sigare          36
#  4 ab    nonsmo           2
#  5 ab    pipe             1
#  6 ab    sigare           1
#  7 b     nonsmo           8
#  8 b     pipe             4
#  9 b     sigare           8
# 10 o     nonsmo          19
# 11 o     pipe            16
# 12 o     sigare          48


## mapping data to ggplot object ##
ggplot_object <- ggplot(
    data = blood_smoke_alive,
    mapping = aes(
        x = factor(BLOOD),      # first categorical variable
        fill = factor(SMOKE),   # second categorical variable
        y = alive_count         # the target quantitative dependent variable
    )
)

## Now use geom_bar(position = "dodge") to draw side-by-side barplot ##
ggplot_object <- ggplot_object +
    theme_solarized(base_size = 14) +
    geom_bar(
        position = "dodge", # set positon = "dodge" to draw side-by-side barplot
        stat = "identity",  # this tells ggplot to use the values in alive_count for y-axis rather than counting rows
        color = "black"   # set border color
    ) +
    scale_fill_brewer(palette = "Dark2", name = "SMOKE") +
    ggtitle("Stacked Barplot of Gear ~ Cylinder") +
    xlab("BLOOD") +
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
