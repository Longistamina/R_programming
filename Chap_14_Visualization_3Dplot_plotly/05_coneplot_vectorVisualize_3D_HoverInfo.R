# A 3D cone plot is the three-dimensional equivalent of a 2D quiver plot, 
# specifically designed to visualize three-dimensional vector fields

# Instead of using traditional arrows, cone plots employ geometric cones to represent vectors, 
# where each cone's position, orientation, and size convey essential information about the vector's magnitude and direction

# In plotly's cone implementation, this is represented using six fundamental arrays
## x - x coordinates of vector field positions
## y - y coordinates of vector field positions
## z - z coordinates of vector field positions
## u - x component of the vector field
## v - y component of the vector field
## w - z component of the vector field

# Each (x, y, z) combination represents the root position (or anchor point, "tail" is most common) of the vector

# Each (u, v, w) combination represents the components of the vector:
## Direction: Which way the vector points from its root position
## Magnitude: How strong/long the vector is
## Displacement: How much to move from the tail to reach the head

# To find the absolute coordinates of the vector HEAD (arrow-end or vertex-end) from the origin (0, 0, 0)
# => need to add the vector components to the tail position:
## Head_x = x + u
## Head_y = y + v  
## Head_z = z + w


### Example ###
# Vector definition
x = 1, y = 2, z = 3    # Tail position
u = 2, v = -1, w = 1   # Vector components

# The vector head is located at:
Head_x = 1 + 2 = 3
Head_y = 2 + (-1) = 1  
Head_z = 3 + 1 = 4

####################################
## Larger sizeref => larger cones ##
####################################

##############

library(plotly)
library(tidyverse)

#-----------------------------------------------------------------------------------------------------------#
#---------------------------------- Basic Single 3D Cone (vector) ------------------------------------------#
#-----------------------------------------------------------------------------------------------------------#

#############################################################################
## Create 3D cone plot object using plot_ly() and add_trace(type = "cone") ##
#############################################################################

single_3Dcone <- plot_ly( # Mapping data
    x = 1, # x-array has only one element => 1 cone (vector)
    y = 1,
    z = 1, 
) %>%
  add_trace( # Add 3D cone plot with u,v,w components to illustrate 3D vector
    type = "cone", # To draw 3D cone plot
    u = 1, # u-array has only one element => 1 cone (vector)
    v = 1,
    w = 0,
    anchor = "tail", # Set as "tail" so that the (x, y, z) will be at the tail of the cone/vector (the non-vertex end)
    sizemode = "raw", # tells Plotly to draw each cone with a length equal to the actual vector norm (√(u²+v²+w²))
    sizeref = 1, #  a scaling parameter controlling how large the cones appear relative to your vector field data
    showscale = FALSE # Remove colorbar
) %>%  
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Single 3D Cone plot", 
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
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
single_3Dcone

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#---------------------------------------------------------------------------------------------------------#
#---------------------------------- Multiple 3D Cones (Vectors) ------------------------------------------#
#---------------------------------------------------------------------------------------------------------#

######################
## Data preparation ##
######################

rotate_x <- function(vector, theta) {
    x = vector[1]
    y = vector[2]
    return(x*cos(theta) - y*sin(theta))
}

rotate_y <- function(vector, theta) {
    x = vector[1]
    y = vector[2]
    return(x*sin(theta) + y*cos(theta))
}

tail_1 = c(0, 0, 0)

tail_2 = c(1, 1, 1) * 0.5

tail_3 = c(
    rotate_x(tail_2, 2*pi/3),
    rotate_y(tail_2, 2*pi/3),
    tail_2[3]
)

tail_4 = c(
    rotate_x(tail_2, -2*pi/3),
    rotate_y(tail_2, -2*pi/3),
    tail_2[3]
)

four_cones <- matrix(
    c(tail_1, tail_2, tail_3, tail_4), 
    ncol = 3, 
    byrow = TRUE
) %>%
  as.data.frame()  %>%
  setNames(c("X", "Y", "Z")) %>%
  mutate(
    U = X * c(0, 1.5, 1.75, 2),
    V = Y * c(0, 1.5, 1.75, 2),
    W = Z + c(-2, 0.5, 0.75, 0.1),
    Norm = sqrt(U^2 + V^2 + W^2)
)

print(four_cones)
#            X          Y   Z          U          V     W
# 1  0.0000000  0.0000000 0.0  0.0000000  0.0000000 -2.00
# 2  0.5000000  0.5000000 0.5  0.7500000  0.7500000  1.00
# 3 -0.6830127  0.1830127 0.5 -1.1952722  0.3202722  1.25
# 4  0.1830127 -0.6830127 0.5  0.3660254 -1.3660254  0.60


#############################################################################
## Create 3D cone plot object using plot_ly() and add_trace(type = "cone") ##
#############################################################################

multi_3Dcone <- plot_ly( # Mapping data
    data = four_cones,
    x = ~X, # x has 4 elements => 4 cones
    y = ~Y,
    z = ~Z
) %>%
  add_trace( # Add 3D cone plot with u,v,w components to illustrate 3D vector
    type = "cone",
    u = ~U,
    v = ~V,
    w = ~W,
    anchor = "tail", # Set as "tail" so that the (x, y, z) will be at the tail of the cone/vector (the non-vertex end)
    sizemode = "raw", # tells Plotly to draw each cone with a length equal to the actual vector norm (√(u²+v²+w²))
    sizeref = 3, #  a scaling parameter controlling how large the cones appear relative to your vector field data
    showscale = TRUE # Show colorbar
) %>%  
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Multiple Cones plot", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            range = c(-4, 4),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            range = c(-4, 4),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            range = c(-4, 4),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>%  
  colorbar( # Customize corlor scale bar
    title = list(text = "Magnitude", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontallMiles per gallony
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
multi_3Dcone

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#-----------------------------------------------------------------------------------------------#
#---------------- Add many layers (lines) of cones and customize HoverInfo ---------------------#
#-----------------------------------------------------------------------------------------------#

#############################################################################
## Create 3D cone plot object using plot_ly() and add_trace(type = "cone") ##
#############################################################################

multilayer_3Dcone <- plot_ly(
    type="cone",
    y = c(1, 2, 3), # Map all these components to the 3D cone plot
    z = c(1, 1, 1), # So that all the cones share the same y, z, u, v and w values
    u = c(1, 2, 3),
    v = c(1, 1, 2),
    w = c(4, 4, 1),
    showscale = F,
    hoverinfo= "u+v+w+norm+name" # Show the u, v, w, norm with the trace/plot's name on the hover text
) %>%
  add_trace(
    name = "base",
    x = c(1, 1, 1) # Add the 1st line/layer of cones on the x = 1 plane (share the same y, z, u, v, w)
) %>%
  add_trace(
    name = "opacity = 0.3",
    x = c(2, 2, 2), # Add the 2nd line/layer of cones on the x = 2 plane (share the same y, z, u, v, w)
    opacity = 0.3
) %>%
  add_trace(
    name = "lighting.ambient = 0.3",
    x = c(3, 3, 3), # Add the 3rd line/layer of cones on the x = 3 plane (share the same y, z, u, v, w)
    lighting = list(ambient = 0.3)
) %>%
  add_trace(
    name = "lighting.diffuse = 0.3",
    x = c(4, 4, 4), # Add the 4th line/layer of cones on the x = 4 plane (share the same y, z, u, v, w)
    lighting = list(diffuse = 0.3)
) %>%
  add_trace(
    name = "lighting.specular = 2",
    x = c(5, 5, 5), # Add the 5th line/layer of cones on the x = 5 plane (share the same y, z, u, v, w)
    lighting = list(specular = 2)
) %>%
  add_trace(
    name = "lighting.roughness = 1",
     x= c(6, 6, 6), # # Add the 6th line/layer of cones on the x = 6 plane (share the same y, z, u, v, w)
    lighting = list(roughness = 1)
) %>%
  add_trace(
    name = "lighting.fresnel = 2",
    x = c(7, 7, 7), # Add the 7th line/layer of cones on the x = 7 plane (share the same y, z, u, v, w)
    lighting = list(fresnel = 2)
) %>%
  add_trace(
    name = "lighting.position x = 0, y = 0, z = 1e5",
    x = c(8, 8, 8), # Add the 8th line/layer of cones on the x = 8 plane (share the same y, z, u, v, w)
    lightposition = list(x = 0, y = 0, z = 1e5)
) %>%  
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Multi-layer Cones plot", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            range = c(0, 9),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            range = c(0, 4),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            range = c(0, 2),
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
multilayer_3Dcone

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#----------------------------------------------------------------------------------------------------------#
#--------------------------------- 3D cone plot for vortex visualization ----------------------------------#
#----------------------------------------------------------------------------------------------------------#

vortex_data <- read.csv('https://raw.githubusercontent.com/plotly/datasets/master/vortex.csv')

head(vortex_data)
#           x         y          z         u             v           w
# 1 -7.139517 -8.664006 -14.882418 0.6365957 -0.3240442877 -0.25067363
# 2 -5.244624 -6.927187 -14.352216 0.6367452 -0.1920362345 -0.01877471
# 3 -6.843954 -7.609499 -14.326971 0.6915515 -0.2658293505 -0.21176062
# 4 -4.897059 -7.083337 -11.078107 0.6713936 -0.2892651122  0.09990938
# 5 -3.030331 -6.394363 -10.957766 0.6898722 -0.1704970181  0.15550378
# 6 -2.146349 -4.485616  -9.441242 0.7576487  0.0004340559  0.42410658


#############################################################################
## Create 3D cone plot object using plot_ly() and add_trace(type = "cone") ##
#############################################################################

vortex_3Dcone <- plot_ly( # Mapping data
  data = vortex_data,
  x = ~x,
  y = ~y,
  z = ~z
) %>%
  add_trace( # Add 3D cone plot with u,v,w components to illustrate 3D vector
    type = "cone",
    u = ~u,
    v = ~v,
    w = ~w,
    sizemode = 'raw',
    sizeref = 20,
    colors = "RdYlGn"
) %>%
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Vortex visualization using 3D Cone Plot", 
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
    )
) %>%  
  colorbar( # Customize corlor scale bar
    title = list(text = "Magnitude", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontallMiles per gallony
    y = 0.8          # above the plot
)

####################
## Display output ##
####################

options(browser = "xdg-open") # For Linux
vortex_3Dcone

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")