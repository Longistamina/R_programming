# conda install -c conda-forge r-plotly
# install.packages("plotly")

library(plotly)
library(tidyverse)


#---------------------------------------------------------#
#----------------- Basic 3D Line Plot --------------------#
#---------------------------------------------------------#

line_data <- read.csv('https://raw.githubusercontent.com/plotly/datasets/master/3d-line1.csv')
line_data$color <- as.factor(line_data$color)
str(line_data)
# 'data.frame':   601 obs. of  4 variables:
#  $ x    : num  100 99.2 99.6 97.9 96.8 ...
#  $ y    : num  0.613 0.59 0.6 0.549 0.516 ...
#  $ z    : num  0.735 0.781 0.763 0.86 0.927 ...
#  $ color: Factor w/ 3 levels "-1","0","1": 2 2 2 2 2 2 2 2 3 2 ...

#############################################################################
## Create 3D line plot object with plot_ly() and add_trace(mode = "lines") ##
#############################################################################

line_3d <- plot_ly( # Mapping data
    data = line_data,
    x = ~x,
    y = ~y,
    z = ~z
) %>%
  add_trace(
    type = "scatter3d",
    mode = "lines", # Pure line plot
    opacity = 1,
    line = list(width = 6, color = ~color, reverscale = FALSE) # customize the line
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
line_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-----------------------------------------------------------------------------#
#----------------- 3D Lines + Markers plot (Spiral Helix) --------------------#
#-----------------------------------------------------------------------------#

x <- c()
y <- c()
z <- c()

for (i in 1:62) {
  r <- 20 * cos(i / 20) # Make the radius changes with cos(i/20)
  x <- c(x, r * cos(i)) # Coordinate X = r*cos(i)
  y <- c(y, r * sin(i)) # Coordinate Y = r*sin(i)
  z <- c(z, i)
}

# The code generates points in three dimensions (x, y, z). 
# The x and y coordinates trace a spiral or helical path, but the radius of the spiral varies with the cosine function, 
# causing the spiral to "pulse" in and out as it rises along the z-axis.


#####################################################################################
## Create 3D line plot object with plot_ly() and add_trace(mode = "lines+markers") ##
#####################################################################################

line_3d = plot_ly( # Mapping data
    x = ~x,
    y = ~y,
    z = ~z,
    color = ~z
) %>%
  add_trace( # add line plot with scatter
    type = "scatter3d",
    mode = "lines+markers", # Associate line plot with scatter plot
    line = list(width = 6, color = ~z, colorscale = "Viridis"), # Customize line plot
    marker = list(size = 3.5, color = ~z, colorscale = "Reds", cmin = -20, cmax = 50)
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Spiral Helix with Lines-Points", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X = r*cos(i)", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y = r*sin(i)", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z = i", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>%  
  colorbar( # Customize the color scaling ladder (colorbar)
    title = list(text = "Color scaling bar", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontally
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
line_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-------------------------------------------------------------------------------#
#----------------- Draw multiple 3D lines using add_trace() --------------------#
#-------------------------------------------------------------------------------#

multilines_data <- read.csv('https://raw.githubusercontent.com/plotly/datasets/master/_3d-line-plot.csv')
str(multilines_data)
# 'data.frame':   1001 obs. of  9 variables:
#  $ x1: num  -0.0145 0.4207 0.472 -1.5981 -1.1697 ...
#  $ y1: num  -0.701 -4.227 -3.345 -5.24 -4.33 ...
#  $ z1: num  0.713 3.2 2.021 1.457 1.932 ...
#  $ x2: num  -0.588 -1.032 -0.955 0.731 2.933 ...
#  $ y2: num  0.278 -0.427 -3.333 -2.834 -1.072 ...
#  $ z2: num  -0.76 -5.4 -7.13 -10.29 -11.5 ...
#  $ x3: num  -0.367 1.469 1.492 2.699 2.657 ...
#  $ y3: num  0.6719 -0.2871 2.0943 -0.0433 0.0191 ...
#  $ z3: num  -0.644 1.194 1.757 -2.086 -3.184 ...

###############################################
## Create 3D line plot object with plot_ly() ##
###############################################

multilines_3d <- plot_ly( # Create the 1st line
    data = multilines_data,
    x = ~x1,
    y = ~y1,
    z = ~z1,
    type = "scatter3d",
    mode = "lines",
    line = list(color = "red", width = 1.5),
    name = "line 1" # Set the name of the 1st line
) %>% 
  add_trace( # Add the 2nd line
    x = ~x2,
    y = ~y2,
    z = ~z2,
    line = list(color = "green", width = 1.5),
    name = "line 2" # Set the name of the 1nd line
) %>% 
  add_trace( # Add the 3rd line
    x = ~x3,
    y = ~y3,
    z = ~z3,
    line = list(color = "blue", width = 1.5),
    name = "line 3" # Set the name of the 3rd line
) %>% layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Draw multiple 3D lines with add_trace()", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    ),
    legend = list( # Customize the legend
        x = 0.8,            
        y = 0.5,            
        font = list(size = 14, color = "#231709"), 
        title = list(text = "Line", font = list(size = 16, color = "#231709"))
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
multilines_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-------------------------------------------------------------#
#----------------- Multiple Density lines --------------------#
#-------------------------------------------------------------#

input_data = data.frame(
    "X" = c(rnorm(100, 10, 5), rnorm(50, 25, 2), rnorm(150, 5, 1)),
    "Group" = c(rep("Group_1", 100), rep("Group_2", 50), rep("Group_3", 150))
)

density_list = with(input_data, tapply(X, INDEX = Group, density)) # calculate the density of X by Group from demo_data

for (group in names(density_list)){
    print(paste(group, length(density_list[[group]]$x), "X values"))
}
# [1] "Group_1 512 X values"
# [1] "Group_2 512 X values"
# [1] "Group_3 512 X values"
## NOTE: despite in input_data, each Group of X has different number of observations
##       => after applying density, the number of X in DENSITY in all the groups are all equal (512)

density_df = data.frame( # Create the density data frame from density list
    "X" = unlist(lapply(density_list, "[[", "x")), # lapply() is list-apply, "[[" is the list indexing, "x" to access the $x in each X[[i]] element
    "Y" = unlist(lapply(density_list, "[[", "y")), # unlist() to make Y.Group_1, Y.Group_2 and Y.Group_3 become Y only
    "Group" = rep(names(density_list), each = length(density_list[[1]]$x))
)             # rep(x, each = n) repeats each element of x, n times, before moving to the next element.
              # Since all the density group has the same number of observations, 
              #       just need to use the first one length(density_list[[1]]$x) for rep()

str(density_df)
# 'data.frame':   1536 obs. of  3 variables:
#  $ X    : num  -6.27 -6.2 -6.13 -6.07 -6 ...
#  $ Y    : num  3.05e-05 3.44e-05 3.89e-05 4.40e-05 4.95e-05 ...
#  $ Group: chr  "Group_1" "Group_1" "Group_1" "Group_1" ...


###############################################
## Create 3D line plot object with plot_ly() ##
###############################################

multidensity_3d <- plot_ly( # Create the 1st line
    data = density_df,
    x = ~X,
    y = ~Y,
    z = ~Group, # Split each group by Z-axis
    color = ~Group, # Mapping color by Group
    colors = "Dark2", # Use Dark2 brewer palette for coloring (only hex code)
    type = "scatter3d",
    mode = "lines",
    line = list(width = 6)
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Draw multiple Density lines split by Z-axis", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-InputData", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-Density", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z-GroupName", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    ),
    legend = list( # Customize the legend
        x = 0.8,            
        y = 0.5,            
        font = list(size = 14, color = "#231709"), 
        title = list(text = "Group Name", font = list(size = 16, color = "#231709"))
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
multidensity_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")