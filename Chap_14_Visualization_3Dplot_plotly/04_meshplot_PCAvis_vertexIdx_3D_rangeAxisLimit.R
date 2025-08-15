# A 3D mesh plot is a visualization that displays data points in three dimensions, 
# connecting them to form a mesh (network of triangles), 
# which is useful for visualizing surfaces, topography, or any spatial data.

# If the number of points > 3
# => Use convex hull algorithm to find the network area

library(plotly)
library(tidyverse)


#-------------------------------------------------------------------------------------------------------------#
#-------------------------------------- Basic 3D Mesh Plot ---------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

x <- runif(50, 0, 1)
y <- runif(50, 0, 1)
z <- runif(50, 0, 1)

mesh3d_fig <- plot_ly( # Mapping data
  x = ~x, 
  y = ~y, z = ~z
) %>% 
  add_trace(type = "mesh3d") # Add mesh3d plot


# Display output
options(browser = "xdg-open") # For Linux
mesh3d_fig

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#------------------------------------------------------------------------------------------------------------#
#------------------ combine Mesh3D + Scatter3D plot for PCA and clustering visualization --------------------#
#------------------------------------------------------------------------------------------------------------#

######################
## Data preparation ##
######################

# Create vectors for each column
pc1 <- c(-0.166, -0.281, 5.920, 22.398, 15.513, 16.683,
           30.447, 27.075, 37.122, 51.159, 59.593, 58.152,
           40.648, 48.886, 42.639)

pc2 <- c(17.746, 20.285, 20.369, 14.760, 14.339, 13.213,
           30.547, 31.638, 31.130, 45.564, 44.097, 43.413,
           48.355, 48.335, 47.803)

pc3 <- c(7.842, -0.304, -0.610, 8.441, 6.930, 16.377,
           37.052, 33.005, 33.389, 33.620, 33.983, 27.413,
           48.008, 50.257, 41.782)

group <- c("Group_1", "Group_1", "Group_1",
           "Group_2", "Group_2", "Group_2",
           "Group_3", "Group_3", "Group_3",
           "Group_4", "Group_4", "Group_4",
           "Group_5", "Group_5", "Group_5")

# Combine into a data frame
df_pca_3comp <- data.frame(
  x_pc1 = pc1,
  y_pc2 = pc2,
  z_pc3 = pc3,
  group = group
)

# View the data frame
head(df_pca_3comp)
#    x_pc1  y_pc2  z_pc3   group
# 1 -0.166 17.746  7.842 Group_1
# 2 -0.281 20.285 -0.304 Group_1
# 3  5.920 20.369 -0.610 Group_1
# 4 22.398 14.760  8.441 Group_2
# 5 15.513 14.339  6.930 Group_2
# 6 16.683 13.213 16.377 Group_2


########################################################################
## create 3D Mesh plot object using add_trace() and "type = 'mesh3d'" ##
########################################################################

mesh3d_pca <- plot_ly( # mapping data
    data = df_pca_3comp,
    x = ~x_pc1,
    y = ~y_pc2,
    z = ~z_pc3
) %>% 
  add_trace( # add mesh3d
    type = "mesh3d",
    split = ~group,
    facecolor = "black",
    opacity = 0.5
) %>%
  add_trace( # draw circle points at each mesh triangle's vertex (data point)
    type = "scatter3d",
    mode = "markers",
    color = ~group,
    colors = "Dark2"
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "PCA visualization with Mesh3D and Scatter3D", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-PC1", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-PC2", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z-PC3", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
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
mesh3d_pca

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")


#------------------------------------------------------------------------------------------------------------#
#------------------------ Draw 3D cube with mesh3D and vertex indices i, j, k -------------------------------#
#------------------------------------------------------------------------------------------------------------#

library(RColorBrewer)

########################################################################
## create 3D Mesh plot object using add_trace() and "type = 'mesh3d'" ##
########################################################################

mesh3d_cube <- plot_ly( # Mapping data
  x = c(0, 0, 1, 1, 0, 0, 1, 1), # 8 elements represent 8 vertices of the cube
  y = c(0, 1, 1, 0, 0, 1, 1, 0), # For example, the second vertex is formed by x=0, y=1, z=0 or (0,1,0)
  z = c(0, 0, 0, 0, 1, 1, 1, 1)
) %>%
  add_trace(
    type = "mesh3d",
    facecolor = sample(brewer.pal(12, "Paired")), # use 12 colors from "Paired" brewer palette for 12 triangles (sample to shuffle the order)

    # i, j and k here are the vertex indices, tell R how to connect vertices to form triangles
    i = c(7, 0, 0, 0, 4, 4, 6, 6, 4, 0, 3, 2), # A 3D cube has 6 faces
    j = c(3, 4, 1, 2, 5, 6, 5, 2, 0, 1, 6, 3), # each face is composed of 2 triangles
    k = c(0, 7, 2, 3, 6, 7, 1, 1, 5, 5, 7, 6)  # => 6 * 2 = 12 elements represent 12 triangles
) 
  # For example, the first triangle (7, 3, 0) is formed by 3 below vertices:
    # vertex 7 (1, 0, 1): x[7] = 1, y[7] = 0, z[7] = 1  (in this case, the index of the first element is 0, not 1)
    # vertex 3 (1, 0, 0): x[3] = 1, y[3] = 0, z[3] = 0
    # vertex 0 (0, 0, 0): x[0] = 0, y[0] = 0, z[0] = 0

mesh3d_cube <- mesh3d_cube %>% layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "3D Cube using Mesh3D and adjusting I, J, K vertex indices", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            range = c(-0.5, 1.5), # Axis limit
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            range = c(-0.5, 1.5), # Axis limit
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y-coordinate", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            range = c(-0.5, 1.5), # Axis limit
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
mesh3d_cube

# options(browser = "open")  # macOS
# options(browser = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe")



#--------------------------------------------------------------------------------------------------------------#

# Explain vertex indices


# Triangle#   i   j   k     Vertices (x y z)                      Cube face
# ---------------------------------------------------------------------------
# 1           7   3   0     (1 0 1) – (1 0 0) – (0 0 0)           front-bottom
# 2           0   4   7     (0 0 0) – (0 0 1) – (1 0 1)           front-bottom
# 3           0   1   2     (0 0 0) – (0 1 0) – (1 1 0)           bottom
# 4           0   2   3     (0 0 0) – (1 1 0) – (1 0 0)           bottom
# 5           4   5   6     (0 0 1) – (0 1 1) – (1 1 1)           top
# 6           4   6   7     (0 0 1) – (1 1 1) – (1 0 1)           top
# 7           6   5   1     (1 1 1) – (0 1 1) – (0 1 0)           back
# 8           6   2   1     (1 1 1) – (1 1 0) – (0 1 0)           back
# 9           4   0   5     (0 0 1) – (0 0 0) – (0 1 1)           left
# 10          0   1   5     (0 0 0) – (0 1 0) – (0 1 1)           left
# 11          3   6   7     (1 0 0) – (1 1 1) – (1 0 1)           right
# 12          2   3   6     (1 1 0) – (1 0 0) – (1 1 1)           right
