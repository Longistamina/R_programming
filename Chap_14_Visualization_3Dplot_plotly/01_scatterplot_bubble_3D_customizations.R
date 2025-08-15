# conda install -c conda-forge r-plotly
# install.packages("plotly")

library(plotly)
library(tidyverse)

data(mtcars)

#---------------------------------------------------------------------------------------------#
#------------------- 3D Scatterplot with Discrete categorical legegend -----------------------#
#---------------------------------------------------------------------------------------------#

##################################
## Prepare categorical variable ##
##################################

print(mtcars$am)
# [1] 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 0 0 0 0 0 1 1 1 1 1 1 1


mtcars$am[which(mtcars$am == 0)] <- "Automatic" # change 0 into automatic
mtcars$am[which(mtcars$am == 1)] <- "Manual"    # change 1 into manual
print(mtcars$am)
#  [1] "Manual"    "Manual"    "Manual"    "Automatic" "Automatic" "Automatic"
#  [7] "Automatic" "Automatic" "Automatic" "Automatic" "Automatic" "Automatic"
# [13] "Automatic" "Automatic" "Automatic" "Automatic" "Automatic" "Manual"   
# [19] "Manual"    "Manual"    "Automatic" "Automatic" "Automatic" "Automatic"
# [25] "Automatic" "Manual"    "Manual"    "Manual"    "Manual"    "Manual"   
# [31] "Manual"    "Manual"  


mtcars$am <- as.factor(mtcars$am) # convert to factor

####################################################################################
## Create 3D scatter plot object with plot_ly() and add_trace(type = "scatter3d") ##
####################################################################################

scatter_3d <- plot_ly( # Mapping data
    data = mtcars,
    x = ~wt, # draw mtcars$wt on x-axis
    y = ~hp, # draw mtcars$hp on y-axis
    z = ~qsec # draw mtcars$qsec on z-axis
) %>% 
  add_trace(
    type = "scatter3d", # draw 3D scatter plot
    mode = "markers", # show only the data points as discrete markers (such as dots or circles) at the specified coordinates
    color = ~am, # to map different colors to different groups/factors defined by mtcars$am
    colors = c('#BF382A', '#0C4B8E'), # The color names, color hexes or palette name to use for color mapping (only hex code)
    marker = list(size = 3) # Customize the point size
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           # Dark gray background
    title = list(
        text = "(z)QSec ~ (x)Weight + (y)Horsepower", # Customize plot title content
        font = list(color = "black", size = 30), # Customize plot title color and size
        x = 0.5,            # 1 = far right, 0 = far left
        y = 0.9            # 1 = top, 0 = bottom, 0.5 = middle
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "Weight", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "Horsepower", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "0.25 Mile time", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    ),
    legend = list( # Customize the legend
        x = 0.8,            # 1 = far right, 0 = far left
        y = 0.5,            # 1 = top, 0 = bottom, 0.5 = middle
        font = list(size = 14, color = "#231709"), # Legend items size and color
        title = list(text = "Tranmission type", font = list(size = 16, color = "#231709"))  # Legend title name and size and color
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
scatter_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#---------------------------------------------------------------------------------------------------------------#
#------------------- 3D Scatterplot with Continuous categorical legegend (Scaling color) -----------------------#
#---------------------------------------------------------------------------------------------------------------#

# Continuous categorical variable:
print(mtcars$mpg)
#  [1] 21.0 21.0 22.8 21.4 18.7 18.1 14.3 24.4 22.8 19.2 17.8 16.4 17.3 15.2 10.4
# [16] 10.4 14.7 32.4 30.4 33.9 21.5 15.5 15.2 13.3 19.2 27.3 26.0 30.4 15.8 19.7
# [31] 15.0 21.4

####################################################################################
## Create 3D scatter plot object with plot_ly() and add_trace(type = "scatter3d") ##
####################################################################################

scatter_3d <- plot_ly(
  data = mtcars,
  x = ~wt,
  y = ~hp,
  z = ~qsec
) %>%
  add_trace(
    type = "scatter3d",
    mode = "markers",
    color = ~mpg,  # Use ~mpg as continuous categorical variable
    colors = c("green", "blue"),  # Set min-max color value: c(min_value_color, max_value_color)
    marker = list(size = 6) # Customize the point size
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "(z)QSec ~ (x)Weight + (y)Horsepower", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Weight", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Horsepower", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "0.25 Mile time", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>%  
  colorbar( # Customize corlor scale bar
    title = list(text = "Miles per gallon", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontally
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
scatter_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#---------------------------------------------------------------------------------------------------------------#
#------------------- 3D Scatter-Bubble Plot using "size = continuous_categorical_variable" ---------------------#
#---------------------------------------------------------------------------------------------------------------#

# Read demographic data
demographic_data <- read.csv("https://raw.githubusercontent.com/plotly/datasets/master/gapminderDataFiveYear.csv")

# Filter Year = 2007 and arrange the data by Continent and Country
demographic_2007 <- demographic_data %>%
    filter(year == 2007) %>%
    arrange(continent, country)

str(demographic_2007)
# 'data.frame':   142 obs. of  6 variables:
#  $ country  : chr  "Algeria" "Angola" "Benin" "Botswana" ...
#  $ year     : int  2007 2007 2007 2007 2007 2007 2007 2007 2007 2007 ...
#  $ pop      : num  33333216 12420476 8078314 1639131 14326203 ...
#  $ continent: chr  "Africa" "Africa" "Africa" "Africa" ...
#  $ lifeExp  : num  72.3 42.7 56.7 50.7 52.3 ...
#  $ gdpPercap: num  6223 4797 1441 12570 1217 ...


####################################################################################
## Create 3D scatter plot object with plot_ly() and add_trace(type = "scatter3d") ##
####################################################################################

bubble_3d <- plot_ly( # Mapping data
    data = demographic_2007,
    x = ~gdpPercap, # GDP per capita (binh quan GPD dau nguoi)
    y = ~lifeExp, # Life expectancy (tuoi tho)
    z = ~pop, # Population (dan so)

                   ######################################################################################
    text = ~paste( ## Customize interactive text shown when the mouse point into a specific data point ##
                   ######################################################################################
        'Country:', country, 
        '<br>Life Expectancy:', lifeExp,  # <br> means "break line", like new-line character "\n"
        '<br>GDP:', gdpPercap,
        '<br>Pop.:', pop
    )
) %>%
  add_trace(
    type = "scatter3d",
    mode = "markers",
    color = ~continent, # Grouping and mapping color based on continent
    colors = "Set1", # Use Brewer "Set1" palette for coloring
    size = ~pop, # Use population as the sizing factor for each data point dot
    marker = list(symbol = "circle", sizemode = "diameter"), # Customize data point shape and size mode
    sizes = c(5, 150) # Define the size range of each data point dot
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           # Dark gray background
    title = list( # Customize plot title, color, size and position
        text = "(y)Life-Expectancy ~ (x)GDP-per-Capita WITH (z)Population as sizing factor in 2007", 
        font = list(color = "black", size = 30), 
        x = 0.5,           
        y = 0.95            
    ),
    scene = list( # Customize the axes
        xaxis = list(
            type = 'log', # Convert to logarithm-10 scale to reduce unit gap
            range = c(2.003297660701705, 5.191505530708712), # Set the range of minimum and maximum values displayed on x-axis
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'),
            title = list( text = "GDP-per-Capita", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            range = c(36.12621671352166, 91.72921793264332), # Set the range of minimum and maximum values displayed on y-axis
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Deep Brown tick values
            title = list( text = "Life-Expectancy", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            type = 'log', # Convert to logarithm-10 scale to reduce unit gap
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'),
            title = list( text = "Population-2007", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    ),
    legend = list( # Customize the legend
        x = 0.8,            
        y = 0.5,            
        font = list(size = 14, color = "#231709"), 
        title = list(text = "Continent", font = list(size = 16, color = "#231709")) 
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
bubble_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")