# conda install -c conda-forge r-sf r-maps r-mapdata

# https://colorbrewer2.org/#

library(tidyverse)
library(ggthemes)
library(maps)
library(mapdata)

##################################
## World map using maps package ##
##################################

# Get world map data using maps package (more reliable)
world_map <- map_data("world")

ggplot_object <- ggplot(
  data = world_map,
  mapping = aes(x = long, y = lat, group = group)
)

ggplot_object <- ggplot_object +
  geom_polygon(
    fill = "#41b6c4", # Fill color for countries
    color = "#253494", # Border color
    size = 0.3,
    alpha = 0.8
  ) +
  coord_fixed(1.3) + # Fixed aspect ratio instead of coord_sf()
  ggtitle("World Map using maps package") +
  theme_void() + # Remove axes and grid
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


###############################################
## Choropleth map: Color-coded by population ##
###############################################

# Get world map data using maps package (more reliable)
world_map <- map_data("world")

# Create population data for major countries
population_data <- data.frame(
  region = c("China", "India", "USA", "Indonesia", "Pakistan", "Brazil", 
             "Nigeria", "Bangladesh", "Russia", "Mexico", "Japan", "Ethiopia", 
             "Philippines", "Egypt", "Vietnam", "Turkey", "Iran", "Germany",
             "Thailand", "United Kingdom", "France", "Italy", "Tanzania",
             "South Africa", "Myanmar", "Kenya", "South Korea", "Colombia"),
  pop_millions = c(1400, 1380, 331, 273, 220, 212, 206, 164, 146, 128, 
                   126, 115, 109, 102, 97, 84, 83, 83, 70, 67, 65, 60, 
                   59, 59, 54, 53, 52, 50)
) %>%
  mutate(
    region = case_when(
      region == "USA" ~ "United States",
      region == "United Kingdom" ~ "UK", 
      TRUE ~ region
    ),
    pop_category = case_when(
      pop_millions < 50 ~ "< 50M",
      pop_millions < 100 ~ "50-100M",
      pop_millions < 200 ~ "100-200M",
      pop_millions < 500 ~ "200-500M",
      TRUE ~ "> 500M"
    ),
    pop_category = factor(pop_category, 
                         levels = c("< 50M", "50-100M", "100-200M", "200-500M", "> 500M"))
  )

# Join population data with map data
world_map_pop <- world_map %>%
  left_join(population_data, by = "region")

ggplot_object <- ggplot(
  data = world_map_pop,
  mapping = aes(x = long, y = lat, group = group, fill = pop_category)
)

ggplot_object <- ggplot_object +
  theme_gray(base_size = 16) +
  geom_polygon(
    color = "white",
    size = 0.3,
    alpha = 0.8
  ) +
  coord_fixed(1.3) + # Maintain aspect ratio
  scale_fill_brewer(
    palette = "YlOrRd", # Yellow to Red palette[1]
    name = "Population\nCategory",
    na.value = "grey90" # Color for countries without data
  ) +
  ggtitle("World Population by Country (Choropleth Map)") +
  theme_void() + # Remove axes and grid
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

ggplot_object


#############################################
## Layered map: Countries + Cities overlay ##
#############################################

# Get European countries using maps package
europe_map <- map_data("world") %>%
  filter(region %in% c("Germany", "France", "Italy", "Spain", "Poland", 
                       "Romania", "Netherlands", "Belgium", "Czech Republic",
                       "Greece", "Portugal", "Hungary", "Sweden", "Austria",
                       "Belarus", "Switzerland", "Bulgaria", "Serbia", 
                       "Denmark", "Finland", "Slovakia", "Norway", "Ireland",
                       "Croatia", "Bosnia and Herzegovina", "Albania", "Lithuania",
                       "Slovenia", "Latvia", "Estonia", "Macedonia", "Moldova"))

# Create GDP data for European countries
europe_gdp <- data.frame(
  region = c("Germany", "France", "Italy", "Spain", "Netherlands", "Poland",
             "Belgium", "Austria", "Sweden", "Ireland", "Denmark", "Finland",
             "Czech Republic", "Romania", "Portugal", "Greece", "Hungary",
             "Slovakia", "Bulgaria", "Croatia", "Slovenia", "Lithuania",
             "Latvia", "Estonia"),
  gdp_billions = c(4259, 2937, 2107, 1394, 909, 679, 529, 482, 541, 399,
                   356, 269, 282, 250, 239, 189, 181, 115, 84, 65, 54, 
                   56, 34, 31),
  stringsAsFactors = FALSE
)

# Join GDP data with map data
europe_map_gdp <- europe_map %>%
  left_join(europe_gdp, by = "region")

# Create major European cities data
major_cities <- data.frame(
  city = c("London", "Berlin", "Madrid", "Rome", "Paris", "Warsaw", 
           "Vienna", "Hamburg", "Budapest", "Barcelona", "Munich", "Prague",
           "Milan", "Naples", "Stockholm", "Amsterdam", "Brussels", "Zurich"),
  country = c("UK", "Germany", "Spain", "Italy", "France", "Poland",
              "Austria", "Germany", "Hungary", "Spain", "Germany", "Czech Republic", 
              "Italy", "Italy", "Sweden", "Netherlands", "Belgium", "Switzerland"),
  lat = c(51.5074, 52.5200, 40.4168, 41.9028, 48.8566, 52.2297,
          48.2082, 53.5511, 47.4979, 41.3851, 48.1351, 50.0755,
          45.4642, 40.8518, 59.3293, 52.3676, 50.8503, 47.3769),
  lon = c(-0.1278, 13.4050, -3.7038, 12.4964, 2.3522, 21.0122,
          16.3738, 9.9937, 19.0402, 2.1734, 11.5820, 14.4378,
          9.1900, 14.2681, 18.0686, 4.9041, 4.3517, 8.5417),
  population = c(9.0, 3.7, 3.2, 2.9, 2.2, 1.8, 1.9, 1.9, 1.8, 1.6, 
                 1.5, 1.3, 1.4, 1.0, 1.0, 0.9, 1.2, 0.4)
)

ggplot_object <- ggplot()

ggplot_object <- ggplot_object +
  # Layer 1: Country polygons with GDP coloring
  geom_polygon(
    data = europe_map_gdp,
    aes(x = long, y = lat, group = group, fill = gdp_billions),
    color = "white",
    size = 0.3,
    alpha = 0.8
  ) +
  # Layer 2: Major cities as points
  geom_point(
    data = major_cities,
    aes(x = lon, y = lat, size = population),
    color = "#FF0000", # Red dots for cities
    alpha = 0.9
  ) +
  # Layer 3: City labels
  geom_text(
    data = major_cities,
    aes(x = lon, y = lat, label = city),
    size = 3,
    fontface = "bold",
    color = "black",
    nudge_y = 0.8, # Offset labels above points
    check_overlap = TRUE
  ) +
  coord_fixed(1.3) +
  # Zoom to Europe
  xlim(-25, 45) + 
  ylim(35, 72) +
  scale_fill_viridis_c(
    trans = "log", # Log transformation for GDP
    name = "GDP\n(Billion USD)",
    na.value = "grey90",
    option = "plasma"
  ) +
  scale_size_continuous(
    name = "Population\n(Millions)",
    range = c(2, 6)
  ) +
  ggtitle("European Countries: GDP with Major Cities") +
  theme_void() +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object


##########################################
## US States choropleth with state data ##
##########################################

# Get US states map data
us_states <- map_data("state")

# Create realistic economic data for all 50 states
state_data <- data.frame(
  region = tolower(state.name),
  unemployment_rate = c(
    3.2, 6.8, 4.1, 3.9, 7.2, 3.8, 4.5, 4.2, 6.9, 3.1,
    2.9, 4.8, 5.1, 3.4, 3.6, 3.2, 4.7, 5.8, 4.0, 4.4,
    4.1, 4.9, 3.7, 5.2, 3.5, 4.2, 6.1, 3.8, 2.8, 4.6,
    5.4, 3.3, 4.8, 3.0, 4.3, 3.9, 5.7, 4.1, 5.3, 3.4,
    2.9, 4.5, 6.3, 3.1, 2.7, 4.0, 5.9, 3.6, 4.4, 3.8
  ),
  stringsAsFactors = FALSE
)

# Join economic data with map data
us_map_data <- us_states %>%
  left_join(state_data, by = "region")

ggplot_object <- ggplot(
  data = us_map_data,
  mapping = aes(x = long, y = lat, group = group, fill = unemployment_rate)
)

ggplot_object <- ggplot_object +
  geom_polygon(
    color = "white",
    size = 0.5,
    alpha = 0.9
  ) +
  coord_fixed(1.3) + # Maintain aspect ratio
  scale_fill_gradient2(
    low = "#2166AC", # Blue for low unemployment
    mid = "#F7F7F7", # Light gray
    high = "#B2182B", # Red for high unemployment
    midpoint = 4.5,
    name = "Unemployment\nRate (%)"
  ) +
  ggtitle("US States: Unemployment Rate Distribution") +
  theme_void() + # Remove axes and grid
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    legend.position = "right"
  )

ggplot_object


###########################################
## City locations with custom projection ##
###########################################

# Get US states map data
us_states <- map_data("state")

# Create major US cities data with realistic coordinates
major_cities <- data.frame(
  city = c("New York", "Los Angeles", "Chicago", "Houston", "Phoenix", 
           "Philadelphia", "San Antonio", "San Diego", "Dallas", "San Jose",
           "Austin", "Jacksonville", "Fort Worth", "Columbus", "Charlotte",
           "Seattle", "Denver", "Boston", "Detroit", "Nashville"),
  state = c("New York", "California", "Illinois", "Texas", "Arizona",
            "Pennsylvania", "Texas", "California", "Texas", "California",
            "Texas", "Florida", "Texas", "Ohio", "North Carolina",
            "Washington", "Colorado", "Massachusetts", "Michigan", "Tennessee"),
  lat = c(40.7128, 34.0522, 41.8781, 29.7604, 33.4484, 39.9526, 29.4241,
          32.7157, 32.7767, 37.3382, 30.2672, 30.3322, 32.7555, 39.9612, 35.2271,
          47.6062, 39.7392, 42.3601, 42.3314, 36.1627),
  lon = c(-74.0060, -118.2437, -87.6298, -95.3698, -112.0740, -75.1652,
          -98.4936, -117.1611, -96.7970, -121.8863, -97.7431, -81.6557,
          -97.3308, -82.9988, -80.8431, -122.3321, -104.9903, -71.0589,
          -83.0458, -86.7816),
  population = c(8.4, 3.9, 2.7, 2.3, 1.7, 1.6, 1.5, 1.4, 1.3, 1.0,
                 0.96, 0.91, 0.90, 0.89, 0.87, 0.75, 0.72, 0.69, 0.67, 0.69)
)

ggplot_object <- ggplot()

ggplot_object <- ggplot_object +
  # Layer 1: US states outline
  geom_polygon(
    data = us_states,
    aes(x = long, y = lat, group = group),
    fill = "lightgray",
    color = "white",
    size = 0.3
  ) +
  # Layer 2: City points sized by population
  geom_point(
    data = major_cities,
    aes(x = lon, y = lat, size = population),
    color = "#253494",
    alpha = 0.7
  ) +
  # Layer 3: City labels
  geom_text(
    data = major_cities,
    aes(x = lon, y = lat, label = city),
    size = 3,
    fontface = "bold",
    nudge_y = 0.8, # Offset labels above points
    check_overlap = TRUE
  ) +
  coord_fixed(1.3) + # Maintain aspect ratio instead of custom projection
  scale_size_continuous(
    name = "Population\n(Millions)",
    range = c(2, 8)
  ) +
  ggtitle("Major US Cities: Population Distribution") +
  theme_void() +
  theme(
    plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplot_object