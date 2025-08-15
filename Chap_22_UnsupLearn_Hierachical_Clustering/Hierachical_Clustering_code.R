library(tidyverse)

df_shopping = read_csv("data_chap_22/shopping_data.csv") %>%
    {column_to_rownames(., var = "CustomerID")}


str(df_shopping)
# 'data.frame':   200 obs. of  4 variables:
#  $ Genre                 : chr  "Male" "Male" "Female" "Female" ...
#  $ Age                   : num  19 21 20 23 31 22 35 23 64 30 ...
#  $ Annual Income (k$)    : num  15 15 16 16 17 17 18 18 19 19 ...
#  $ Spending Score (1-100): num  39 81 6 77 40 76 6 94 3 72 ...


head(df_shopping)
#       Genre Age Annual Income (k$) Spending Score (1-100)
# 0001   Male  19                 15                     39
# 0002   Male  21                 15                     81
# 0003 Female  20                 16                      6
# 0004 Female  23                 16                     77
# 0005 Female  31                 17                     40
# 0006 Female  22                 17                     76


#-------------------------------------------------------------------------------------------------------------#
#-------------------------------------------- Preprocessing data ---------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

########################
## Clean column names ##
########################

df_processed <- df_shopping %>%
    {
        clean_names <- gsub("[\\(\\)]", "", names(.))   # Remove parentheses
        clean_names <- gsub("\\$", "USD", clean_names) # Replace $ to USD
        clean_names <- gsub("\\s+|\\-", "_", clean_names)  # Replace one or more space characters or hyphen to one underscore "_"
        names(.) <- clean_names
        .
    }

head(df_processed)
#       Genre Age Annual_Income_kUSD Spending_Score_1_100
# 0001   Male  19                 15                   39
# 0002   Male  21                 15                   81
# 0003 Female  20                 16                    6
# 0004 Female  23                 16                   77
# 0005 Female  31                 17                   40
# 0006 Female  22                 17                   76


#########################
## Check for NA values ##
#########################

df_processed %>% 
    summarise(
        across(
            everything(), 
            ~ sum(is.na(.))
        )
    ) %>%
    {t(.)} 

# Genre                   0
# Age                     0
# Annual_Income_kUSD      0
# Spending_Score_1_100    0


###############################
## Encoding categorical data ##
###############################

df_processed <- df_processed %>%
    mutate(Genre = if_else(Genre == "Male", 1, 0)) # Do this instead of factor() because clustering accepts numeric data only


head(df_processed)
#      Genre Age Annual_Income_kUSD Spending_Score_1_100
# 0001     1  19                 15                   39
# 0002     1  21                 15                   81
# 0003     0  20                 16                    6
# 0004     0  23                 16                   77
# 0005     0  31                 17                   40
# 0006     0  22                 17                   76


############################################
## Draw multiple boxplox to check outlier ##
############################################

library(RColorBrewer)
library(ggthemes)
library(gridExtra)
library(grid)

num_vars_count <- ncol(select_if(df_processed, is.numeric))
num_vars_name <- colnames(select_if(df_processed, is.numeric))

color_palette <- brewer.pal(8, "Dark2")

multi_box <- list()

for (var_index in 1:num_vars_count){
    color_index <- ((var_index - 1) %% length(color_palette)) + 1 # This will prevent the color_index from exceeding the number of colors in the palette
    var_name <- num_vars_name[var_index]

    single_box <- ggplot(data = df_processed) +
    geom_boxplot(
        aes(y = .data[[var_name]]),
        fill = color_palette[color_index]
    ) +
    ylab("") + 
    scale_x_discrete(name = var_name, limits = NULL) +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold")
    )

    multi_box[[var_name]] <- single_box
}

grid.arrange(
    grobs = multi_box,
    ncol = 3, nrow = if_else(num_vars_count%%3 == 0, num_vars_count%/%3, num_vars_count%/%3 + 1),
    top = textGrob("Multiple Plot Dashboard", 
    gp = gpar(fontsize = 20, font = 2, col = "#123e96", face = "bold"))
)

## Only one outlier, CAN use MIN MAX SCALING or STANDARD SCALING


#####################################
## Check for normality and scaling ##
#####################################

library(rstatix)

shapiro_test(
    data = df_processed,
    vars = colnames(df_processed)
)
#   variable             statistic        p
# 1 Age                      0.952 2.71e- 6
# 2 Annual_Income_kUSD       0.978 3.54e- 3
# 3 Genre                    0.631 1.47e-20
# 4 Spending_Score_1_100     0.969 2.42e- 4

## CANNOT use standard scaler => MinMax Scaling

df_processed <- df_processed %>%
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~{ # # Applied min-max scaling
                x <- .
                (x - range(x)[1]) / (range(x)[2] - range(x)[1]) # range(x)[1] is min and range(x)[2] is max
            } 
        )
    )

str(df_processed)
#  $ Genre               : num  1 1 0 0 0 0 0 0 1 0 ...
#  $ Age                 : num  0.0192 0.0577 0.0385 0.0962 0.25 ...
#  $ Annual_Income_kUSD  : num  0 0 0.0082 0.0082 0.0164 ...
#  $ Spending_Score_1_100: num  0.388 0.816 0.051 0.776 0.398 ...


##########################################################
## Calculate the Hopkins statistic get_clust_tendency() ##
##########################################################

# conda install -c conda-forge r-factoextra
# install.packages("factoextra")

library(factoextra)

res <- get_clust_tendency(
    data = df_processed,
    n = nrow(df_processed) - 1,
    graph = TRUE
)

# Display Hopkins statistic (0 ~ 1): H stat >= 0.75 means strong clustering tendency (threshold is 0.5)
res$hopkins_stat
# 0.8141949

# Display the heatmap plot
res$plot
# Red: high similarity => tends to belong to the same group
# Blue: low similarity => belongs to different groups

## The result shows that this dataset can be clustered


#-------------------------------------------------------------------------------------------------------------#
#------------------- Define function to optimize clustering methods and number of clusters -------------------#
#-------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-cluster r-dendextend
# install.packages(c("cluster", "dendextend"))

library(cluster)
library(dendextend)

optimize_hc <- function(data, max_k = 10,
                        methods = c("complete", "average", "single", "ward.D2"),
                        dist_method = "euclidean", min_k = 2, verbose = TRUE) {
  D  <- dist(data, method = dist_method)   # distance matrix once
  res_list <- list()
  summary_df <- data.frame()
  
  for (m in methods) {
    hc <- hclust(D, method = m)
    ac <- if (m %in% c("complete", "average", "single", "ward"))
            agnes(data, method = m)$ac else NA
    for (k in min_k:max_k) {
      cl <- cutree(hc, k)
      sil <- silhouette(cl, D)
      avg <- mean(sil[, 3])
      summary_df <- rbind(summary_df, data.frame(
        method = m, k = k, silhouette = avg, agglom_coef = ac
      ))
    }
    res_list[[m]] <- list(hclust = hc, ac = ac)
  }
  
  # pick best combo by silhouette
  best_row <- summary_df[which.max(summary_df$silhouette), ]
  best_hc  <- res_list[[best_row$method]]$hclust
  
  if (verbose) {
    cat("\n===== OPTIMIZATION RESULTS =====\n")
    print(best_row)
  }
  
  list(
    best_hc = best_hc,
    best_method = best_row$method,
    best_k = best_row$k,
    all_stats = summary_df,
    dist_mat = D
  )
}


#------------------------------------------------------------------------------------------------------------------#
#--------------------------------------- Run optimize to get the best model ---------------------------------------#
#------------------------------------------------------------------------------------------------------------------#

# Run optimization
opt <- optimize_hc(df_processed, max_k = 15)

# Display optimized info
opt$best_hc
opt$best_k
opt$dist_mat

# Get the cluster vector:
clusters <- cutree(opt$best_hc, k = opt$best_k)
print(clusters)
# 0001 0002 0003 0004 0005 0006 0007 0008 0009 0010 0011 0012 0013 0014 0015 0016 
#    1    1    2    2    2    2    2    2    1    2    1    2    2    2    1    1 
# 0017 0018 0019 0020 0021 0022 0023 0024 0025 0026 0027 0028 0029 0030 0031 0032 
#    2    1    1    2    1    1    2    1    2    1    2    1    2    2    1    2 


###################################################################
## Put the "cluster" vector as a new column to the original data ##
###################################################################

df_shopping_cluster <- df_shopping %>%
    { # Clean the column names first
        clean_names <- gsub("[\\(\\)]", "", names(.))   # Remove parentheses
        clean_names <- gsub("\\$", "USD", clean_names) # Replace $ to USD
        clean_names <- gsub("\\s+|\\-", "_", clean_names)  # Replace one or more space characters or hyphen to one underscore "_"
        names(.) <- clean_names
        .
    } %>%
    mutate(Cluster = as.factor(clusters)) # Add cluster column

head(df_shopping_cluster)
#       Genre Age Annual_Income_kUSD Spending_Score_1_100 Cluster
# 0001   Male  19                 15                   39       4
# 0002   Male  21                 15                   81       4
# 0003 Female  20                 16                    6       2
# 0004 Female  23                 16                   77       3
# 0005 Female  31                 17                   40       3
# 0006 Female  22                 17                   76       3


#------------------------------------------------------------------------------------------------------------------#
#--------------------------------------- Draw dendogram and silhoutte plot ----------------------------------------#
#------------------------------------------------------------------------------------------------------------------#

best_hc <- opt$best_hc
best_k  <- opt$best_k
D       <- opt$dist_mat

# Draw dendrogram
dend <- as.dendrogram(best_hc) %>%
  set("branches_k_color", k = best_k) %>%
  set("labels_colors", k = best_k) %>%
  set("labels_cex", 0.7)
plot(dend, main = paste("Enhanced Dendrogram (k =", best_k, ")"))

# Draw Silhouette plot
cl  <- cutree(best_hc, k = best_k)
sil <- silhouette(cl, D)
plot(sil, col = rainbow(best_k)[cl], main = "Silhouette Plot")


#------------------------------------------------------------------------------------------------------------#
#---------------------------------- Report and Explain the Clustering Results -------------------------------#
#------------------------------------------------------------------------------------------------------------#

#########################################
## Explain using desciptive statistics ##
#########################################

for (cluster in sort(unique(df_shopping_cluster$Cluster))) {
    df_cluster <- df_shopping_cluster %>% 
        filter(Cluster == cluster) %>%
        select(-Cluster)

    cat("----- Cluster", cluster, "-----\n")
    
    # Print the quantile summary (was missing print())
    df_cluster %>%
        reframe(
            across(
                where(is.numeric),
                ~quantile(., probs = seq(0, 1, 0.25), na.rm = TRUE, names = FALSE)
            )
        ) %>%
        {
            rownames(.) <- c("Min", "Q1", "Q2", "Q3", "Max")
            print(.)  # Added print() here
        }
    
    # Fixed syntax for checking non-numeric columns
    for (col in colnames(df_cluster)) {
        if (!is.numeric(df_cluster[[col]])) {  # Fixed: added parentheses, used !, and [[col]]
            cat("\nColumn:", col)
            print(table(df_cluster[[col]]))
        }
    }
    cat("\n")
}

# ----- Cluster 1 -----
#       Age Annual_Income_kUSD Spending_Score_1_100
# Min 18.00               15.0                  1.0
# Q1  27.75               45.5                 24.5
# Q2  37.00               62.5                 50.0
# Q3  50.50               78.0                 70.0
# Max 70.00              137.0                 97.0

# Column: Genre
# Male 
#   88 

# ----- Cluster 2 -----
#      Age Annual_Income_kUSD Spending_Score_1_100
# Min 18.0              16.00                    5
# Q1  29.0              39.75                   35
# Q2  35.0              60.00                   50
# Q3  47.5              77.25                   73
# Max 68.0             126.00                   99

# Column: Genre
# Female 
#    112


#########################################################
## Explain using univariate ggplot boxplot and barplot ##
#########################################################

multi_plot = list()

for (var_name in colnames(df_shopping_cluster)){
    if (var_name == "Cluster"){
        next
    }

    else if (is.numeric(df_shopping_cluster[[var_name]])){ # Use boxplot for quantitative variables
        plot <- ggplot(data = df_shopping_cluster) +
        geom_boxplot(
            aes(
                x = Cluster, 
                y = .data[[var_name]], 
                fill = Cluster
            ),
            notch = TRUE
        ) +
        ggtitle(var_name) +
        ylab("") + 
        xlab("Cluster") +
        theme(
            plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
            axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
            axis.text.x = element_text(size = 15, face = "bold"),
            axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
            axis.text.y = element_text(size = 15, face = "bold")
        )
    }

    else { # Use barplot for categorical variable
        plot <- ggplot(data = df_shopping_cluster) +
        geom_bar(
            aes(
                x = Cluster,
                fill = .data[[var_name]]
            ),
            position = "dodge"
        ) +
        scale_fill_brewer(type = "qual", palette = "Dark2") + # Fixed: proper color scale
        ggtitle(var_name) +
        ylab("") + 
        xlab("Cluster") +
        theme(
            plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
            axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
            axis.text.x = element_text(size = 15, face = "bold"),
            axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
            axis.text.y = element_text(size = 15, face = "bold")
        )
    }
    
    multi_plot[[var_name]] <- plot

}

grid.arrange(
    grobs = multi_plot,
    ncol = 2, nrow = if_else(length(multi_plot)%%2 == 0, num_vars_count%/%2, num_vars_count%/%2 + 1)
)


##############################
## 3D visualize with plotly ##
##############################

# Based on the result of univariate plot => use 3 variables: Age, Spending_Score and Genre

library(plotly)

options(browser = "xdg-open")

plot_ly(
    data = df_shopping_cluster,
    x = ~Age,
    y = ~Spending_Score_1_100,
    z = ~Genre,
    text = ~paste(
        "Age:", Age,
        "<br>Genre:", Genre,
        "<br>Spending Score:", Spending_Score_1_100,
        "<br>Anual Income (k$):", Annual_Income_kUSD,
        "<br>Cluster:", Cluster
    )
) %>%
  add_trace(
    type = "scatter3d",
    mode = "markers",
    color = ~Cluster,
    colors = "Dark2",
    size = ~Annual_Income_kUSD,
    marker = list(symbol = "circle", sizemode = "diameter")
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           # Dark gray background
    title = list( # Customize plot title, color, size and position
        text = "Shopping data Hierachical Clustering", 
        font = list(color = "black", size = 30), 
        x = 0.5,           
        y = 0.95            
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'),
            title = list( text = "Age", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            tickfont = list(color = 'rgb(46, 3, 89)'), # Deep Brown tick values
            title = list( text = "Spending Score (1-100)", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'),
            title = list( text = "Genre", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    ),
    legend = list( # Customize the legend
        x = 0.8,            
        y = 0.5,            
        font = list(size = 14, color = "#231709"), 
        title = list(text = "Cluster", font = list(size = 16, color = "#231709")) 
    )
)

#------------------------------------------------------------------------------------------------------#
#--------------------------------- Predict Cluster for new inputs -------------------------------------#
#------------------------------------------------------------------------------------------------------#

########################
## Create demo inputs ##
########################

set.seed(42)
df_new <- df_shopping_cluster %>%
    sample_frac(0.1) %>%
    select(-Cluster) %>%
    mutate(Genre = if_else(Genre == "Male", 1, 0)) %>% # Encode Genre to 0-1
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~{ # # Applied min-max scaling
                x <- .
                (x - range(x)[1]) / (range(x)[2] - range(x)[1]) # range(x)[1] is min and range(x)[2] is max
            } 
        )
    )

print(df_new)
#      Genre        Age Annual_Income_kUSD Spending_Score_1_100
# 0049     0 0.19607843         0.14912281            0.3707865
# 0065     1 0.86274510         0.21929825            0.4719101
# 0153     0 0.49019608         0.48245614            0.1235955
# 0074     0 0.80392157         0.23684211            0.5280899
# 0146     1 0.17647059         0.47368421            0.9887640
# 0122     0 0.37254902         0.38596491            0.3483146
# 0200     1 0.21568627         1.00000000            0.8314607
# 0128     1 0.41176471         0.42105263            0.9662921
# 0047     0 0.60784314         0.14912281            0.5168539
# 0024     1 0.23529412         0.01754386            0.7191011
# 0071     1 1.00000000         0.22807018            0.5168539
# 0100     1 0.01960784         0.33333333            0.4494382
# 0089     0 0.29411765         0.30701754            0.5730337
# 0165     1 0.60784314         0.54385965            0.1910112
# 0110     1 0.92156863         0.35087719            0.4382022
# 0020     0 0.31372549         0.00000000            1.0000000
# 0154     0 0.37254902         0.48245614            0.7528090
# 0114     1 0.00000000         0.35964912            0.4157303
# 0111     1 0.90196078         0.35087719            0.4831461
# 0131     1 0.54901961         0.42105263            0.0000000


########################################
## Predict Cluster for the new inputs ##
########################################

#----------------------
# Method 1: Nearest Centroid Approach
# Calculate centroids of existing clusters and assign new points to nearest centroid
#----------------------

# Get existing cluster assignments
existing_clusters <- cutree(opt$best_hc, k = opt$best_k)

# Calculate centroids for each cluster using processed training data
cluster_centroids <- df_processed %>%
    mutate(cluster = existing_clusters) %>%
    group_by(cluster) %>%
    summarise(across(everything(), mean), .groups = 'drop') %>%
    select(-cluster)

print("Cluster Centroids:")
print(cluster_centroids)

# Function to predict cluster for new data using nearest centroid
predict_hc_centroid <- function(new_data, centroids) {
    predictions <- numeric(nrow(new_data))
    
    for (i in 1:nrow(new_data)) {
        # Calculate distances to all centroids
        distances <- apply(centroids, 1, function(centroid) {
            sqrt(sum((new_data[i, ] - centroid)^2))
        })
        # Assign to nearest centroid
        predictions[i] <- which.min(distances)
    }
    
    return(predictions)
}

# Predict clusters for new data
predicted_clusters_centroid <- predict_hc_centroid(df_new, cluster_centroids)
print("Predicted clusters (Centroid method):")
print(predicted_clusters_centroid)


#----------------------
# Method 2: K-Nearest Neighbors Approach
# For each new point, find K nearest training points and assign majority cluster
#----------------------

predict_hc_knn <- function(new_data, training_data, training_clusters, k = 5) {
    predictions <- numeric(nrow(new_data))
    
    for (i in 1:nrow(new_data)) {
        # Calculate distances to all training points
        distances <- apply(training_data, 1, function(train_point) {
            sqrt(sum((new_data[i, ] - train_point)^2))
        })
        
        # Find K nearest neighbors
        nearest_indices <- order(distances)[1:min(k, length(distances))]
        nearest_clusters <- training_clusters[nearest_indices]
        
        # Assign majority cluster
        predictions[i] <- as.numeric(names(sort(table(nearest_clusters), decreasing = TRUE))[1])
    }
    
    return(predictions)
}

# Predict using KNN approach
predicted_clusters_knn <- predict_hc_knn(df_new, df_processed, existing_clusters, k = 5)
print("Predicted clusters (KNN method):")
print(predicted_clusters_knn)


#----------------------
# Method 3: Distance to Cluster Points Approach
# Calculate average distance to all points in each cluster
#----------------------

predict_hc_distance <- function(new_data, training_data, training_clusters) {
    predictions <- numeric(nrow(new_data))
    unique_clusters <- unique(training_clusters)
    
    for (i in 1:nrow(new_data)) {
        cluster_distances <- numeric(length(unique_clusters))
        
        for (j in seq_along(unique_clusters)) {
            cluster_points <- training_data[training_clusters == unique_clusters[j], ]
            distances_to_cluster <- apply(cluster_points, 1, function(cluster_point) {
                sqrt(sum((new_data[i, ] - cluster_point)^2))
            })
            cluster_distances[j] <- mean(distances_to_cluster)
        }
        
        predictions[i] <- unique_clusters[which.min(cluster_distances)]
    }
    
    return(predictions)
}

# Predict using distance approach
predicted_clusters_distance <- predict_hc_distance(df_new, df_processed, existing_clusters)
print("Predicted clusters (Distance method):")
print(predicted_clusters_distance)


#----------------------
# Compare all three methods
#----------------------

comparison_df <- data.frame(
    Row = rownames(df_new),
    Centroid = predicted_clusters_centroid,
    KNN = predicted_clusters_knn,
    Distance = predicted_clusters_distance
)

print("Comparison of prediction methods:")
print(comparison_df)

# Add predictions back to the new data for visualization
df_new_with_predictions <- df_new %>%
    mutate(
        Predicted_Cluster_Centroid = as.factor(predicted_clusters_centroid),
        Predicted_Cluster_KNN = as.factor(predicted_clusters_knn),
        Predicted_Cluster_Distance = as.factor(predicted_clusters_distance)
    )


#----------------------
# Recommended: Use the Centroid method as it's most common and interpretable
#----------------------

print("\n=== RECOMMENDED PREDICTIONS (Centroid Method) ===")
final_predictions <- predicted_clusters_centroid
names(final_predictions) <- rownames(df_new)
print(final_predictions)

# Convert back to original scale for interpretation
df_new_original_scale <- df_shopping_cluster %>%
    slice(as.numeric(gsub("^0*", "", rownames(df_new)))) %>%
    select(-Cluster) %>%
    mutate(Predicted_Cluster = as.factor(final_predictions))

print("\nNew data with predictions (original scale):")
print(df_new_original_scale)