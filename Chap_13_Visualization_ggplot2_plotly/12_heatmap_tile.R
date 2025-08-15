# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)

# geom_tile() in ggplot helps draw heatmap

################################
## Create sample heatmap data ##
################################

set.seed(123)
heatmap_data <- expand.grid(
  x_var = paste0("X", 1:8),
  y_var = paste0("Y", 1:6)
) %>%
  mutate(
    value = runif(48, 0, 10) # Random values between 0-10
  )

head(heatmap_data)
#   x_var y_var    value
# 1    X1    Y1 2.875775
# 2    X2    Y1 7.883051
# 3    X3    Y1 4.089769
# 4    X4    Y1 8.830174
# 5    X5    Y1 9.404673
# 6    X6    Y1 0.455565


###################
## Basic heatmap ##
###################

ggplot_object <- ggplot(
  data = heatmap_data,
  mapping = aes(x = x_var, y = y_var, fill = value)
)

ggplot_object <- ggplot_object +
  geom_tile(
    color = "white", # Border color between tiles[4]
    lwd = 1.5, # Border width[4]
    linetype = 1 # Border line type[4]
  ) +
  coord_fixed() + # Keep square aspect ratio[4]
  scale_fill_gradient(
    low = "white", 
    high = "#253494", # Dark blue
    name = "Value"
  ) +
  ggtitle("Basic Heatmap with geom_tile()") +
  xlab("X Categories") +
  ylab("Y Categories") +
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


#######################################
## Heatmap with text values on tiles ##
#######################################

ggplot_object <- ggplot(
  data = heatmap_data,
  mapping = aes(x = x_var, y = y_var, fill = value)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_tile(
    color = "black",
    lwd = 1,
    alpha = 0.9
  ) +
  geom_text(
    aes(label = round(value, 1)), # Add rounded values as text[4]
    color = "black",
    size = 4,
    fontface = "bold"
  ) +
  coord_fixed() +
  scale_fill_gradient2(
    low = "#075AFF", # Blue
    mid = "#FFFFCC", # Light yellow  
    high = "#FF0000", # Red[4]
    midpoint = 5, # Set midpoint for color scale
    name = "Value"
  ) +
  ggtitle("Heatmap with Value Labels") +
  xlab("X Categories") +
  ylab("Y Categories") +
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


########################################
## Heatmap with Viridis color palette ##
########################################

library(viridis) # install.packages("viridis")
                 # conda install -c conda-forge r-viridis

ggplot_object <- ggplot(
  data = heatmap_data,
  mapping = aes(x = x_var, y = y_var, fill = value)
)

ggplot_object <- ggplot_object +
  geom_tile(color = "white", lwd = 0.5) +
  coord_fixed() +
  scale_fill_viridis(
    discrete = FALSE, # For continuous variable[2]
    option = "plasma", # Viridis color option
    name = "Value"
  ) +
  ggtitle("Heatmap with Viridis Color Palette") +
  xlab("X Categories") +
  ylab("Y Categories") +
  theme_minimal() +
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
