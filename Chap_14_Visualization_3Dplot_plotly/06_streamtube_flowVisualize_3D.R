# streamtube plots represent a sophisticated and powerful visualization technique 
# for displaying three-dimensional vector fields

# It represents a continuous version of a cone plot (3D quiver plot) and serves as an advanced method 
# for visualizing vector field data in three-dimensional space

# The concept builds upon the mathematical foundation of streamlines, 
# which are curves tangent to velocity vectors at every point in a flow field

# In plotly's streamtube implementation, this is represented using six fundamental arrays
## x - x coordinates of vector field positions
## y - y coordinates of vector field positions
## z - z coordinates of vector field positions
## u - x component of the vector field
## v - y component of the vector field
## w - z component of the vector field

# The visualization automatically generates tubular structures that follow the flow paths, 
# with the tubes' appearance providing visual cues about the underlying vector field properties.

library(tidyverse)
library(plotly)


#-----------------------------------------------------------------------------------------------------#
#--------------------------------- Basic 3D streamtube + cone ----------------------------------------#
#-----------------------------------------------------------------------------------------------------#

df = read.csv('https://raw.githubusercontent.com/plotly/datasets/master/streamtube-basic.csv')
head(df)

str(df)

print(df)

options(browser = "xdg-open")
plot_ly(
    data = df,
    x = ~x,
    y = ~y,
    z = ~z,
    showscale = FALSE
) %>%
  add_trace(
    type = "cone",
    u = ~u,
    v = ~v,
    w = ~w
) %>%
  add_trace(
    type = "streamtube",
    u = ~u,
    v = ~v,
    w = ~w
)

#---------------------------------------------------------------------------------------------------------#
#--------------------------------- Starting Position and Segments ----------------------------------------#
#---------------------------------------------------------------------------------------------------------#

df = read.csv('https://raw.githubusercontent.com/plotly/datasets/master/streamtube-wind.csv')

fig <- df %>%
  plot_ly(
    type = 'streamtube',
    x = ~x,
    y = ~y,
    z = ~z,
    u = ~u,
    v = ~v,
    w = ~w,
    starts = list( # specifies the starting positions in 3D space from which the streamtubes are integrated and drawn through the vector field defined by (u, v, w) over the grid (x, y, z)
      x = rep(80, 16), # The lengths of starts$x, starts$y, and starts$z must match; 
      y = rep(c(20,30,40,50), 4), # the number of tubes equals the length of these vectors.
      z = c(rep(0,4),rep(5,4),rep(10,4),rep(15,4))
    ),
    sizeref = 0.3,
    showscale = F,
    maxdisplayed = 3000
  ) 
fig <- fig %>%
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "Multiple Streamtubes", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list(
      aspectratio = list(
        x = 2,
        y = 1,
        z = 1
      ),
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
    margin = list(
      t = 20, b = 20, l = 20, r = 20
    )
  )

fig
