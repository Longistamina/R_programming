library(tidyverse)

# Load and clean data
df_marketing <- read_csv("Chap_25_DimReduce_UMAP/data_chap_25/marketing_data.csv") %>%
  {
    clean_names <- gsub("\\.|\\s", "_", names(.)) # Replace "." and "space character" with underscore "_"
    names(.) <- clean_names
    .
  }

str(df_marketing)
# spc_tbl_ [156 × 26] (S3: spec_tbl_df/tbl_df/tbl/data.frame)
#  $ week                     : num [1:156] 19 20 21 22 23 24 25 26 27 28 ...
#  $ Year                     : num [1:156] 2010 2010 2010 2010 2010 2010 2010 2010 2010 2010 ...
#  $ Market_Share             : num [1:156] 38.4 36.8 35.2 35 32.4 ...
#  $ Av_Price_per_kg          : num [1:156] 7.61 7.6 7.63 7.22 7.7 7.74 7.75 7.44 7.45 7.64 ...
#  $ Non-Promo_Price_per_kg   : num [1:156] 7.77 7.8 7.85 7.76 7.78 7.77 7.77 7.68 7.7 7.79 ...
#  $ Promo_Vol_Share          : num [1:156] 26.9 29.4 27.3 52.5 16.1 ...
#  $ Total_Weigh              : num [1:156] 84 84 82 88 82 83 81 83 83 85 ...
#  $ Share_of_Ean_Weigh       : num [1:156] 19.3 18.9 19.1 18.7 18.6 ...
#  $ Avg_price_vs_PLB         : num [1:156] 2.01 2 2.07 1.9 2.18 2.41 2.26 1.94 2 2.49 ...
#  $ Non_promo_price_vs_PLB   : num [1:156] 2.2 2.19 2.23 2.12 2.15 2.19 2.19 2.08 2.16 2.26 ...
#  $ Promo_vol_sh_index_vs_PLB: num [1:156] 2.02 1.59 1.03 1.04 0.66 0.35 0.62 2.78 4.37 0.85 ...
#  $ Total_cm_shelf           : num [1:156] 754253 752249 750244 748240 746236 ...
#  $ Shelf_share              : num [1:156] 0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 ...
#  $ Top_of_mind              : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Spontaneous              : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Aided                    : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Penetration              : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Competitor               : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ GRP_radio                : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Reach_radio              : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ GRP_TV                   : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Reach_TV                 : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Reach_cinema             : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ GRP_outdoor              : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ GRP_print                : num [1:156] NA NA NA NA NA NA NA NA NA NA ...
#  $ Share_of_spend           : num [1:156] NA NA NA NA NA NA NA NA NA NA ...


#----------------------------------------------------------------------------------------------------#
#---------------------------------------- Preprocessing ---------------------------------------------#
#----------------------------------------------------------------------------------------------------#

#####################
## NA values count ##
#####################

df_marketing %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  {t(.)}
# week                         0
# Year                         0
# Market_Share                 0
# Av_Price_per_kg              0
# Non-Promo_Price_per_kg       0
# Promo_Vol_Share              0
# Total_Weigh                  0
# Share_of_Ean_Weigh           0
# Avg_price_vs_PLB             0
# Non_promo_price_vs_PLB       0
# Promo_vol_sh_index_vs_PLB    0
# Total_cm_shelf               0
# Shelf_share                  0
# Top_of_mind                 33
# Spontaneous                 33
# Aided                       33
# Penetration                 33
# Competitor                  45
# GRP_radio                  142
# Reach_radio                142
# GRP_TV                     104
# Reach_TV                   104
# Reach_cinema               138
# GRP_outdoor                155
# GRP_print                  134
# Share_of_spend              40

## => REMOVE GRP_radio, Reach_radio, GRP_TV, Reach_TV, Reach_cinema, GRP_outdoor, GRP_print columns since there are too much NA (> 2/3)
## => Use imputer to fill NA values for Top_of_mind, Spontaneous, Aided, Penetration, Share_of_spend

remain_cols <- df_marketing %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  {as.data.frame(t(.))} %>%
  filter(.[, 1] < 100) %>% # Only keeps the row that has NA count < 100
  {rownames(.)} # Get the variables name (as row names)

print(remain_cols)
#  [1] "week"                      "Year"                     
#  [3] "Market_Share"              "Av_Price_per_kg"          
#  [5] "Non-Promo_Price_per_kg"    "Promo_Vol_Share"          
#  [7] "Total_Weigh"               "Share_of_Ean_Weigh"       
#  [9] "Avg_price_vs_PLB"          "Non_promo_price_vs_PLB"   
# [11] "Promo_vol_sh_index_vs_PLB" "Total_cm_shelf"           
# [13] "Shelf_share"               "Top_of_mind"              
# [15] "Spontaneous"               "Aided"                    
# [17] "Penetration"               "Competitor"               
# [19] "Share_of_spend" 


##################################
## Use mice to impute NA values ##
##################################

library(mice)  # For missing value imputation

df_marketing_clean <- df_marketing %>%
  select(remain_cols) %>%
  {
    mice( # train imputer
      data = .,
      m = 5, # specifies how many complete datasets mice will create through multiple imputation
      method = "rf", # Apply "rf" (random forest) imputation algorithm for all columns
      maxit = 5, # controls how many iteration cycles the algorithm runs
      seed = 42 # For reproducible output
    )
  } %>%
  complete( # use imputer to impute missing values
    data = .,
    action = 4
  )

str(df_marketing_clean)
# 'data.frame':   156 obs. of  19 variables:
#  $ week                     : num  19 20 21 22 23 24 25 26 27 28 ...
#  $ Year                     : num  2010 2010 2010 2010 2010 2010 2010 2010 2010 2010 ...
#  $ Market_Share             : num  38.4 36.8 35.2 35 32.4 ...
#  $ Av_Price_per_kg          : num  7.61 7.6 7.63 7.22 7.7 7.74 7.75 7.44 7.45 7.64 ...
#  $ Non-Promo_Price_per_kg   : num  7.77 7.8 7.85 7.76 7.78 7.77 7.77 7.68 7.7 7.79 ...
#  $ Promo_Vol_Share          : num  26.9 29.4 27.3 52.5 16.1 ...
#  $ Total_Weigh              : num  84 84 82 88 82 83 81 83 83 85 ...
#  $ Share_of_Ean_Weigh       : num  19.3 18.9 19.1 18.7 18.6 ...
#  $ Avg_price_vs_PLB         : num  2.01 2 2.07 1.9 2.18 2.41 2.26 1.94 2 2.49 ...
#  $ Non_promo_price_vs_PLB   : num  2.2 2.19 2.23 2.12 2.15 2.19 2.19 2.08 2.16 2.26 ...
#  $ Promo_vol_sh_index_vs_PLB: num  2.02 1.59 1.03 1.04 0.66 0.35 0.62 2.78 4.37 0.85 ...
#  $ Total_cm_shelf           : num  754253 752249 750244 748240 746236 ...
#  $ Shelf_share              : num  0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 0.25 ...
#  $ Top_of_mind              : num  46.5 48.1 50.9 48.1 46.5 48.1 47.8 43.8 48.1 53.8 ...
#  $ Spontaneous              : num  76 76 76 77.9 77.9 77.3 77.9 68.6 77.5 78.7 ...
#  $ Aided                    : num  95.7 98.1 98.1 98.1 98.1 98.1 98.1 95.7 98.6 98.1 ...
#  $ Penetration              : num  0 0 68.7 72.5 0 67.6 0 70 0 68.7 ...
#  $ Competitor               : num  0.2 0.6 3.9 0.8 3.2 3.2 1.2 0.2 1.2 3.7 ...
#  $ Share_of_spend           : num  79.9 20.8 41.6 52.5 0 ...


#-------------------------------------------------------------------------------------------------#
#---------------------------------------- Running UMAP -------------------------------------------#
#-------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-uwot
# install.packages("uwot")

library(uwot)  # For UMAP implementation

###################################################
## Running and create a UMAP object using umap() ##
###################################################

# Prepare data for UMAP (exclude time variables if not needed for dimensionality reduction)
umap_data <- df_marketing_clean %>%
  select(-week, -Year) # Remove time-related variables typically not used in UMAP

# Scale the data for UMAP
umap_data_scaled <- scale(umap_data)

# Run UMAP with default parameters
umap_marketing <- umap(
  X = umap_data_scaled, # Scaled data matrix
  n_neighbors = 15, # Number of nearest neighbors
  n_components = 2, # Number of components (default for visualization)
  min_dist = 0.1, # Minimum distance between points in low-dimensional space
  spread = 1.0, # Scale of embedded points
  metric = "euclidean", # Distance metric
  verbose = TRUE, # Show progress
  ret_model = TRUE # Return model for potential future use
)

# For 3D UMAP
umap_marketing_3d <- umap(
  X = umap_data_scaled,
  n_neighbors = 15,
  n_components = 3, # 3D embedding
  min_dist = 0.1,
  spread = 1.0,
  metric = "euclidean",
  verbose = TRUE
)

###########################################
## Access the UMAP embedding coordinates ##
###########################################

class(umap_marketing) # "list"

# The UMAP embedding coordinates
print(head(umap_marketing))
# $embedding
#               [,1]         [,2]
#   [1,]  5.72430247  0.397483398
#   [2,]  5.88441819  0.908194352
#   [3,]  6.24456519  1.508793641
#   [4,]  4.77617234  0.231949378
#   [5,]  5.76294250  1.826022912

# $scale_info
# NULL

# $search_k
# [1] 1500

# $local_connectivity
# [1] 1

# $n_epochs
# [1] 500

# $alpha
# [1] 1


#---------
## Draw 2D UMAP 
#---------

library(plotly)  # For interactive plotting

umap_2D <- ggplot(
  data = as.data.frame(umap_marketing$embedding),
  mapping = aes(
    x = V1,
    y = V2
  )
) +
  geom_point(size = 5, shape = 21, stroke = 1.5, fill = "yellow") +
  ggtitle("UMAP 2 Components visualization") +
  xlab("UMAP1") +
  ylab("UMAP2") +
  theme(
    legend.position = "right",
    plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
    axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
    axis.text.x = element_text(size = 15, face = "bold"),
    axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
    axis.text.y = element_text(size = 15, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14, face = "bold")
  )

ggplotly(umap_2D)


#---------
## Draw 3D UMAP
#---------

library(plotly)  # For interactive plotting

umap_3D <- plot_ly( # Mapping data
  data = as.data.frame(umap_marketing_3d),
  x = ~V1, # draw UMAP1 on x-axis
  y = ~V2, # draw UMAP2 on y-axis
  z = ~V3  # draw UMAP3 on z-axis
) %>%
  add_trace(
    type = "scatter3d", # draw 3D scatter plot
    mode = "markers", # show only the data points as discrete markers
    marker = list(size = 6) # Customize the point size
  ) %>%
  layout(
    paper_bgcolor = '#C5C6D0', # Dark gray background
    title = list(
      text = "UMAP 3 Components visualization", # Customize plot title content
      font = list(color = "black", size = 30), # Customize plot title color and size
      x = 0.5, # 1 = far right, 0 = far left
      y = 0.9 # 1 = top, 0 = bottom, 0.5 = middle
    ),
    scene = list( # Customize the axes
      xaxis = list(
        gridcolor = '#111111', # black gridlines
        tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
        title = list(text = "UMAP1", font = list(color = "#081d58", size = 20), tickfont = list(size = 15))
      ),
      yaxis = list(
        gridcolor = '#111111', # black gridlines
        tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
        title = list(text = "UMAP2", font = list(color = "#081d58", size = 20), tickfont = list(size = 15))
      ),
      zaxis = list(
        gridcolor = '#111111', # black gridlines
        tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
        title = list(text = "UMAP3", font = list(color = "#081d58", size = 20), tickfont = list(size = 15))
      )
    )
  )

umap_3D


##################################################################################
##                 UMAP Parameter Analysis and Interpretation                   ##
##################################################################################

#-------------
## Calculate local neighborhood preservation
#-------------

# UMAP doesn't have direct equivalent to PCA's explained variance
# Instead, we can analyze the quality of the embedding through different metrics

# Function to calculate trustworthiness (how well local neighborhoods are preserved)
calculate_trustworthiness <- function(X_original, X_embedded, k = 12) {
  n <- nrow(X_original)
  
  # Calculate k-nearest neighbors in original space
  nn_orig <- FNN::get.knn(X_original, k = k)$nn.index
  
  # Calculate k-nearest neighbors in embedded space  
  nn_embed <- FNN::get.knn(X_embedded, k = k)$nn.index
  
  # Calculate trustworthiness
  trustworthiness <- 0
  for (i in 1:n) {
    # Find points that are k-nearest neighbors in embedded space but not in original space
    false_neighbors <- setdiff(nn_embed[i, ], nn_orig[i, ])
    
    if (length(false_neighbors) > 0) {
      # Calculate rank of false neighbors in original space
      orig_ranks <- rank(-as.numeric(dist(rbind(X_original[i, ], X_original)))[2:(n+1)])
      false_neighbor_ranks <- orig_ranks[false_neighbors]
      
      # Subtract k from ranks and sum
      trustworthiness <- trustworthiness + sum(pmax(0, false_neighbor_ranks - k))
    }
  }
  
  # Normalize
  max_possible <- n * k * (2 * n - 3 * k - 1) / 2
  return(1 - (2 * trustworthiness) / max_possible)
}

# Calculate trustworthiness for different k values
k_values <- c(5, 10, 15, 20)
trustworthiness_scores <- sapply(k_values, function(k) {
  calculate_trustworthiness(umap_data_scaled, umap_marketing$embedding, k = k)
})

trustworthiness_df <- data.frame(
  k = k_values,
  trustworthiness = trustworthiness_scores
)

print("Trustworthiness scores for different k values:") # HIGHER IS BETTER
print(trustworthiness_df)
#    k trustworthiness
# 1  5       0.3272869
# 2 10       0.3974906
# 3 15       0.4553306
# 4 20       0.4944836


#-------------
## Visualize UMAP parameter effects
#-------------

# Compare different UMAP parameters
n_neighbors_values <- c(5, 15, 30, 50)
min_dist_values <- c(0.01, 0.1, 0.5, 0.8)

# Function to create UMAP with different parameters
create_umap_comparison <- function(n_neighbors_val, min_dist_val) {
  umap_result <- umap(
    X = umap_data_scaled,
    n_neighbors = n_neighbors_val,
    n_components = 2,
    min_dist = min_dist_val,
    verbose = FALSE
  )
  
  return(data.frame(
    UMAP1 = umap_result[, 1],
    UMAP2 = umap_result[, 2],
    n_neighbors = n_neighbors_val,
    min_dist = min_dist_val,
    parameter_combo = paste("n_neighbors:", n_neighbors_val, "min_dist:", min_dist_val)
  ))
}

# Create comparison plots for different parameter combinations
umap_comparison_data <- expand.grid(
  n_neighbors = c(5, 15, 30),
  min_dist = c(0.01, 0.1, 0.5)
) %>%
  rowwise() %>%
  do({
    create_umap_comparison(.$n_neighbors, .$min_dist)
  }) %>%
  ungroup()

# Plot parameter comparison
param_comparison_plot <- ggplot(
  umap_comparison_data,
  aes(x = UMAP1, y = UMAP2)
) +
  geom_point(size = 2, alpha = 0.7, color = "#5e0f0f") +
  facet_wrap(~ parameter_combo, scales = "free") +
  ggtitle("UMAP Parameter Comparison") +
  theme_minimal() +
  theme(
    plot.title = element_text(color = "#123e96", size = 16, face = "bold", hjust = 0.5),
    strip.text = element_text(size = 10, face = "bold")
  )

print(param_comparison_plot)


##################################################################################
##                         Summary and Interpretation                           ##
##################################################################################

cat("\n=== UMAP Analysis Summary ===\n")
cat("Dataset dimensions:", nrow(umap_data_scaled), "observations,", ncol(umap_data_scaled), "variables\n")
cat("UMAP embedding dimensions: 2D and 3D\n")
cat("\nUMAP Parameters used:\n")
cat("- n_neighbors: 15 (balance between local and global structure)\n")
cat("- min_dist: 0.1 (moderate clustering tightness)\n")
cat("- metric: euclidean\n")
cat("\nTrustworthiness scores indicate how well local neighborhoods are preserved\n")
cat("Higher scores (closer to 1) indicate better preservation of local structure\n")

# Key differences from PCA to note in comments:
cat("\n=== Key Differences from PCA ===\n")
cat("1. UMAP is non-linear, while PCA is linear\n")
cat("2. UMAP preserves local neighborhood structure better\n")
cat("3. UMAP doesn't have explained variance ratio like PCA\n")
cat("4. UMAP is better for visualization of complex, non-linear relationships\n")
cat("5. UMAP parameters (n_neighbors, min_dist) control local vs global structure preservation\n")

# Note about the differences in interpretation
## NOTE: Unlike PCA, UMAP components don't have inherent ordering by importance
## The trustworthiness metric helps evaluate the quality of the dimensional reduction
## UMAP is particularly good at preserving local neighborhoods and revealing cluster structure
## The choice of n_neighbors affects the balance between local and global structure preservation
## min_dist controls how tightly points can be clustered in the low-dimensional space