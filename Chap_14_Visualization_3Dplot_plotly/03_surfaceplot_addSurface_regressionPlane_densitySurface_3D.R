# conda install -c conda-forge r-plotly
# install.packages("plotly")

library(plotly)
library(tidyverse)


#----------------------------------------#
#-------------- Data prepare ------------#
#----------------------------------------#

# volcano is a numeric matrix included in R, 
# representing topographic information of Auckland's Maungawhau (Mt. Eden) volcano.

x_coordinate = 1:nrow(volcano) # 1 2 3 .... 87
y_coordinate = 1:ncol(volcano) # 1 2 3 .... 61
z_elevation = volcano # a numeric matrix represents the elevation of a volcano's (x,y) point above sea level.


#-----------------------------------------------------------------------------#
#----------------------------- Basic 3D surface ------------------------------#
#-----------------------------------------------------------------------------#

####################################################################
## Create 3D surface plot object with plot_ly() and add_surface() ##
####################################################################

surface_volcano <- plot_ly( # Create a plotly object first
    x = x_coordinate,
    y = y_coordinate,
    z = z_elevation # Must be a NUMERIC MATRIX
) %>%
  add_surface( # Add surface
    colors = c("darkgreen", "#EC753A") # Set min-max color value: c(min_value_color, max_value_color) (only hex code)
    # colorscale = list(
    #     c(0, "green"), # color of the minimum datapoint
    #     c(1, "rgb(213,62,15)")  # color of the maximum datapoint
    # )
) %>%
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Auckland's Maungawhau (Mt. Eden) volcano", 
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
            title = list( text = "Z-evaluation", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>% 
  colorbar( # Customize the color scaling ladder (colorbar)
    title = list(text = "Evaluation", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontally
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
surface_volcano

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-------------------------------------------------------------------------------------#
#----------------------------- 3D surface with Contours ------------------------------#
#-------------------------------------------------------------------------------------#

#####################################################################
## Create 3D surface plot object with plot_ly() and add contours() ##
#####################################################################

surface_volcano <- plot_ly( # Mapping data
    x = x_coordinate,
    y = y_coordinate,
    z = z_elevation # Must be a NUMERIC MATRIX
) %>%  
  add_surface( # Add surface
    colors = c("darkgreen", "#EC753A"),
    # colorscale = list(
    #     c(0, "green"), # color of the minimum datapoint
    #     c(1, "rgb(213,62,15)")  # color of the maximum datapoint
    # )
    contours = list( # add contours
        z = list(
            start = 108.0, # The starting value for contour lines (drawn contours higher than this value)
            end = 150.0, # The ending value for contour lines (drawn contours lower than this value)
            show = TRUE, # If TRUE, contour lines are displayed on the plot.
            usecolormap = TRUE, #  If TRUE, contour lines will use the plot’s colormap for coloring.
            highlightcolor = "rgb(53, 67, 196)", # Specifies the color used to highlight contour lines (hex or rgb)
            project=list(z=TRUE) # projects the contour lines onto the z-plane
        ),
        y = list(show = TRUE, usecolormap = TRUE, highlightcolor = "rgb(116, 21, 140)", project=list(y=TRUE))
    )
) %>%
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Auckland's Maungawhau (Mt. Eden) volcano", 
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
            title = list( text = "Z-elevation", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>% 
  colorbar( # Customize the color scaling ladder (colorbar)
    title = list(text = "Evaluation", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontally
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
surface_volcano

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-----------------------------------------------------------------------------------------------------#
#----------------------------- multiple 3D surfaces using add_surface() ------------------------------#
#-----------------------------------------------------------------------------------------------------#

# Define grid
x_carpet <- seq(-10, 10, length.out = 50)
y_carpet <- seq(-10, 10, length.out = 50)

z_carpet_1 <- outer(
    X = x_carpet, 
    Y = y_carpet, 
    FUN = function(x, y) 0.5*sin(x/2) + 0.3*cos(y/3)
)  # Return a numeric matrix
   # 2 units above ground, wavy, visually similar to a flying carpet.


z_carpet_2 <- z_carpet_1 + 5 # 3 units above the first carpet
z_carpet_3 <- z_carpet_2 + 5 # 3 units above the second carpet


#########################################################
## Create multiple 3D surfaces plot with add_surface() ##
#########################################################

multi_surface <- plot_ly( # Create the first surface
    x = x_carpet,
    y = y_carpet,
    z = z_carpet_1,
    type = "surface",
    name = "Carpet 1",
    colorbar = list(
        title = list(text = "Carpet 1", size = 16),
        orientation = "v",
        x = 0.8,
        y = NULL # Let the function define y automatically
    )
) %>%
  add_surface( # add second carpet
    z = z_carpet_2,
    name = "Carpet_2",
    colorscale = list(
        c(0, 0.5, 1),
        c("blue", "purple", "red")
    ),
    colorbar = list(
        title = list(text = "Carpet 2", size = 16),
        orientation = "v",
        x = 0.8,
        y = NULL # Let the function define y automatically
    )
) %>%
  add_surface( # add third carpet
    z = z_carpet_3,
    name = "Carpet 3",
    colorscale = list(c(0, "black"), c(1, "brown")),
    colorbar = list(
        title = list(text = "Carpet 3", size = 16),
        orientation = "v",
        x = 0.8, 
        y = NULL # Let the function define y automatically
    )
) %>%  
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Multiple Surfaces Plot", 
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
            title = list( text = "Z-elevation", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
multi_surface

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#--------------------------------------------------------------------------------------------#
#----------------------------- draw 3D Linear Regression plane ------------------------------#
#--------------------------------------------------------------------------------------------#

######################
## Data preparation ##
######################

df_marketing = read_csv(
    file = "Chap_14_Visualization_3Dplot_plotly/marketing.csv",
    id = NULL
)

head(df_marketing)
#   youtube facebook newspaper sales
# 1   276.      45.4      83.0 26.5 
# 2    53.4     47.2      54.1 12.5 
# 3    20.6     55.1      83.2 11.2 
# 4   182.      49.6      70.2 22.2 
# 5   217.      13.0      70.1 15.5 
# 6    10.4     58.7      90    8.64


lm_yt_fb_sales <- lm( # Create model Sales ~ Youtbe + Facebook
    formula = sales ~ youtube + facebook, # Y ~ X
    data = df_marketing
)

# Create sequences for the grid
youtube_seq <- seq(from = min(df_marketing$youtube), to = max(df_marketing$youtube), length.out = 50)
facebook_seq <- seq(from = min(df_marketing$facebook), to = max(df_marketing$facebook), length.out = 50)

# Create a grid of all combinations
grid_data <- expand.grid(
  youtube = youtube_seq,
  facebook = facebook_seq
)

# Generate predictions for the entire grid
grid_predictions <- predict(lm_yt_fb_sales, newdata = grid_data)

# Convert predictions to a matrix for surface plotting
sales_predict_surface <- matrix(grid_predictions, nrow = length(youtube_seq), ncol = length(facebook_seq))


###################################################
## Create 3D Regression Plane with add_surface() ##
###################################################

regession_3Dplane <- plot_ly() %>%
  add_trace( # Visualize TRUE values with 3D scatter
    type = "scatter3d",
    data = df_marketing,
    x = ~youtube,
    y = ~facebook,
    z = ~sales,
    mode = "markers",
    colors = "darkblue",
    marker = list(size = 4),
    name = "True sales"
) %>%
  add_trace( # Visualize PREDICT values with 3D surface
    type = "surface",
    x = youtube_seq,
    y = facebook_seq,
    z = sales_predict_surface,
    opacity = 0.5,
    colorscale = list(c(0, "green"), c(1, "green")),
    name = "Predicted sales",
    showscale = F
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Sales ~ Youtube + Facebook", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X = Youtube", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y = Facebook", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z = Sales", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
regession_3Dplane

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")

#-------------------------------------------------------------------------------------------#
#----------------------------- draw bivariate Density Surface ------------------------------#
#-------------------------------------------------------------------------------------------#

kd <- with( # Create a density matrix from 2 variables "duration" and "waiting" of "geyser" data
    MASS::geyser, 
    MASS::kde2d(duration, waiting, n = 50) # n = 50 means use only the first 50 data points to create density
)

## Plotting ##
kd_3d <- plot_ly(
    x = kd$x, 
    y = kd$y, 
    z = kd$z,
    type = "surface"
)

options(browser = "xdg-open") # For Linux
kd_3d

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")