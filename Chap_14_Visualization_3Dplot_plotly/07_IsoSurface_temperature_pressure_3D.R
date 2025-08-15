# Isosurface plots are three-dimensional visualizations that display surfaces where all points have the same scalar value within a 3D space.

# They represent the 3D equivalent of contour lines on a 2D map, 
# creating surfaces of constant value (such as temperature, pressure, or density) throughout a volume

# The term "isosurface" combines "iso" (meaning "same") and "surface" - literally surfaces of equal value. 
# These plots are particularly powerful for visualizing complex 3D data structures and understanding how scalar fields behave in three-dimensional space.

# Coordinate arrays: x, y, z specifying 3D positions
# Value array: value containing scalar values at each coordinate point
# Isosurface range: isomin and isomax defining the range of values to visualize

library(plotly)
library(tidyverse)

#---------------------------------------------------------------------------------------------------------------------#
#--------------------------------------------- 1. BASIC ISOSURFACE PLOT ----------------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

# Create a simple 3D grid with scalar values
fig_basic <- plot_ly(
  type = 'isosurface',
  x = c(0,0,0,0,1,1,1,1),        # X coordinates
  y = c(1,0,1,0,1,0,1,0),        # Y coordinates  
  z = c(1,1,0,0,1,1,0,0),        # Z coordinates
  value = c(2,2,2,2,6,6,6,6),    # Scalar values at each point
  isomin = 2,                     # Minimum isosurface value
  isomax = 6                      # Maximum isosurface value
)

fig_basic

# The surface created by 4 points (0, 1, 1); (0, 0, 1); (0, 1, 0) and (0, 0, 0) share the same iso-value = 2
# The remaining 4 points establish a surface share the same iso-value = 6


#---------------------------------------------------------------------------------------------------------------------#
#--------------------------------- 2. ISOSURFACE PLOT ILLUSTRATES TEMPERATURE ----------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

######################
## Data preparation ##
######################

x_seq <- seq(2, 12, 0.5)
y_seq <- seq(2, 20, 0.5)
z_seq <- c(1.5, 2)

metal_plate <- expand.grid(x = x_seq, y = y_seq, z = z_seq)

set.seed(42)
metal_plate <- metal_plate %>%
  mutate(
    temperature = if_else(
      between(x, 4, 8) & between(y, 8, 15) & (z == 2),
      runif(n(), min = 75, max = 95), # Assign temperature (75 ~ 90) for points where 4<x<6 and 8<y<15 and z = 2
      runif(n(), min = 20, max = 50) # Assign temperature (20 ~ 40) for other points
    )
  )


##########################################################
## Draw IsoSurface 3D plot to visualize the temperature ##
##########################################################

isosurface_metalplate <- plot_ly(
  data = metal_plate,
  type = 'isosurface',
  x = ~x,        # X coordinates
  y = ~y,        # Y coordinates  
  z = ~z,        # Z coordinate
  value = ~temperature,    # Scalar values at each point
  isomin = min(metal_plate$temperature),                     # Minimum isosurface value
  isomax = max(metal_plate$temperature),                     # Maximum isosurface value
  colors = c("blue", "#19ba19", "yellow", "orange", "red")
) %>%
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Use IsoSurface to visualize the temperature of a metal plate", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
          range = c(0, 15),          
          gridcolor = '#111111',      
          tickfont = list(color = 'rgb(46, 3, 89)'), 
          title = list( text = "X-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
          range = c(0, 25), 
          gridcolor = '#111111',      
          tickfont = list(color = 'rgb(46, 3, 89)'), 
          title = list( text = "Y-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
          range = c(0, 5),
          gridcolor = '#111111',      
          tickfont = list(color = 'rgb(46, 3, 89)'), 
          title = list( text = "Z-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
) %>%  
  colorbar( # Customize corlor scale bar
    title = list(text = "Temperature (celcius)", font = list(size = 16)),
    orientation = "v",  # vertical
    x = 0.8,           # center horizontally
    y = 0.8          # above the plot
)

isosurface_metalplate


#---------------------------------------------------------------------------------------------------------------------#
#---------------------------------------- 3. ADVANCED ISOSURFACE WITH SLICES -----------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

# Load example dataset from plotly
df <- read.csv('https://raw.githubusercontent.com/plotly/datasets/master/clebsch-cubic.csv')

fig_advanced <- plot_ly(
  df,
  type = 'isosurface',
  x = ~x,
  y = ~y,
  z = ~z,
  value = ~value,
  isomin = -100,
  isomax = 100,
  colorscale = 'RdBu',            # Color scheme
  surface = list(show = TRUE, count = 1),  # Surface settings
  slices = list(z = list(         # Add cross-sectional slices
    show = TRUE, 
    locations = c(-0.3, 0.5)
  )),
  caps = list(                    # Control visibility of caps
    x = list(show = FALSE),
    y = list(show = FALSE),
    z = list(show = FALSE)
  )
)

# Customize layout
fig_advanced <- fig_advanced %>%
  layout(
    title = "Advanced Isosurface with Slices",
    margin = list(t = 0, l = 0, b = 0),
    scene = list(
      camera = list(
        eye = list(x = 1.86, y = 0.61, z = 0.98)
      )
    )
  )

fig_advanced


#---------------------------------------------------------------------------------------------------------------------#
#----------------------------------------- 4. MULTIPLE ISOSURFACES WITH CAPS -----------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

# Load example dataset from plotly
df <- read.csv('https://raw.githubusercontent.com/plotly/datasets/master/clebsch-cubic.csv')

fig_multiple <- plot_ly(
  df,
  type = 'isosurface',
  x = ~x,
  y = ~y,
  z = ~z,
  value = ~value,
  isomin = -10,
  isomax = 10,
  surface = list(
    show = TRUE, 
    count = 4,           # Number of isosurfaces
    fill = 0.8,          # Fill opacity
    pattern = 'odd'      # Pattern for surfaces
  ),
  caps = list(           # Show caps on all sides
    x = list(show = TRUE),
    y = list(show = TRUE),
    z = list(show = TRUE)
  )
)

fig_multiple <- fig_multiple %>%
  layout(
    title = "Multiple Isosurfaces with Caps",
    margin = list(t = 0, l = 0, b = 0),
    scene = list(
      camera = list(
        eye = list(x = 1.86, y = 0.61, z = 0.98)
      )
    )
  )

fig_multiple

#---------------------------------------------------------------------------------------------------------------------#
#-------------------------------------- 4. CREATING DATA FOR ISOSURFACE PLOTS ----------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

# Example: Creating a 3D scalar field (e.g., temperature distribution)
# Generate 3D grid
x_seq <- seq(-2, 2, length.out = 20)
y_seq <- seq(-2, 2, length.out = 20)  
z_seq <- seq(-2, 2, length.out = 20)

# Create all combinations of coordinates
grid_data <- expand.grid(x = x_seq, y = y_seq, z = z_seq)

# Calculate scalar values (example: distance from origin)
grid_data$value <- with(grid_data, sqrt(x^2 + y^2 + z^2))

# Create isosurface plot
fig_custom <- plot_ly(
  grid_data,
  type = 'isosurface',
  x = ~x,
  y = ~y,
  z = ~z,
  value = ~value,
  isomin = 0.5,
  isomax = 2.0,
  colorscale = 'Viridis',
  opacity = 0.8
)

fig_custom <- fig_custom %>%
  layout(
    title = "Custom 3D Scalar Field Isosurface",
    scene = list(
      xaxis = list(title = "X"),
      yaxis = list(title = "Y"),
      zaxis = list(title = "Z")
    )
  )

fig_custom

# ========================================
# KEY PARAMETERS EXPLANATION:
# ========================================

# type = 'isosurface'    - Specifies isosurface plot type
# x, y, z               - 3D coordinates of data points
# value                 - Scalar values at each coordinate point
# isomin, isomax        - Range of isosurface values to display
# colorscale            - Color palette ('Viridis', 'RdBu', etc.)
# surface$count         - Number of isosurface levels
# surface$fill          - Opacity of surfaces
# slices                - Cross-sectional slices
# caps                  - End caps visibility
# opacity               - Overall transparency
