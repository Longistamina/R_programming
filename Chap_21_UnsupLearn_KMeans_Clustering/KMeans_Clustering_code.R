library(tidyverse)

df_shopping = read_csv("Chap_21_UnsupLearn_KMeans_Clustering/data_chap_21/shopping_data.csv") %>%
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


#--------------------------------------------------------------------------------------------------------------#
#------------------------------------------- Create KMeans Clustering Model -----------------------------------#
#--------------------------------------------------------------------------------------------------------------#

###############################################################
## Use elbow method to find the optimal K number of clusters ##
###############################################################

# Initialize the wss vector
wss <- numeric(10)  # or wss <- vector("numeric", 10)

for (i in 1:10) {
    wss[i] = sum(
        kmeans(
            x = df_processed,
            centers = i,
            nstart = nrow(df_processed)/10
        )$withinss
    )
}

print(wss)
#  [1] 86.681482 37.272272 29.552858 22.390960 19.060907 16.410163 14.204916
#  [8] 12.241608 10.575856  9.379502

# Plot the elbow
ggplot(mapping = aes(x = 1:10, y = wss)) +
    geom_line(
        color = "darkgreen", # Line color
        size = 1.5, # Line thickness
        linetype = "solid" # Line type
    ) +
    geom_point(
        color = "brown", # Point color
        size = 3, # Point size
        alpha = 0.8
    ) +
    ggtitle("Elbow plot to choose optimal K number of clusters") +
    scale_x_discrete(name = "K", limits = factor(1:10)) +
    ylab("Sum of Errors") +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold")
    )

## Choose K = 2, 3 or 4


###################################
## Perform Clustering with K = 4 ##
###################################

shopping_cluster <- kmeans(
    x = df_processed,
    centers = 4,
    nstart = nrow(df_processed)/10
)

# Display the result
print(shopping_cluster)

# Cluster means:
#   Genre       Age Annual_Income_kUSD Spending_Score_1_100
# 1     1 0.6045673          0.3886612            0.2878401
# 2     0 0.5790210          0.3591654            0.3447124
# 3     0 0.2007422          0.3661202            0.6804511
# 4     1 0.1971154          0.3852459            0.7211735

# Clustering vector:
# 0001 0002 0003 0004 0005 0006 0007 0008 0009 0010 0011 0012 0013 0014 0015 0016 
#    4    4    2    3    3    3    2    3    1    3    1    3    2    3    1    4 
# 0017 0018 0019 0020 0021 0022 0023 0024 0025 0026 0027 0028 0029 0030 0031 0032 
#    2    4    1    3    1    4    2    4    2    4    2    4    2    3    1    3 
# 0033 0034 0035 0036 0037 0038 0039 0040 0041 0042 0043 0044 0045 0046 0047 0048 
#    1    4    2    3    2    3    2    3    2    4    1    3    2    3    2    3 
# 0049 0050 0051 0052 0053 0054 0055 0056 0057 0058 0059 0060 0061 0062 0063 0064 
#    3    3    2    4    3    1    2    1    2    1    3    1    1    4    2    2 
# 0065 0066 0067 0068 0069 0070 0071 0072 0073 0074 0075 0076 0077 0078 0079 0080 
#    1    4    2    2    4    3    1    2    2    2    1    4    2    1    3    2 
# 0081 0082 0083 0084 0085 0086 0087 0088 0089 0090 0091 0092 0093 0094 0095 0096 
#    1    4    1    2    3    1    2    3    3    2    2    4    1    2    3    4 
# 0097 0098 0099 0100 0101 0102 0103 0104 0105 0106 0107 0108 0109 0110 0111 0112 
#    2    3    1    4    3    2    1    4    1    3    2    1    1    1    1    3 
# 0113 0114 0115 0116 0117 0118 0119 0120 0121 0122 0123 0124 0125 0126 0127 0128 
#    2    4    3    3    2    2    2    2    4    2    3    4    3    3    1    4 
# 0129 0130 0131 0132 0133 0134 0135 0136 0137 0138 0139 0140 0141 0142 0143 0144 
#    1    4    1    4    3    3    1    3    2    4    1    3    2    4    3    3 
# 0145 0146 0147 0148 0149 0150 0151 0152 0153 0154 0155 0156 0157 0158 0159 0160 
#    1    4    1    3    2    4    1    4    2    3    2    3    1    3    1    3 
# 0161 0162 0163 0164 0165 0166 0167 0168 0169 0170 0171 0172 0173 0174 0175 0176 
#    2    3    1    3    1    3    1    3    2    4    1    4    1    4    2    3 
# 0177 0178 0179 0180 0181 0182 0183 0184 0185 0186 0187 0188 0189 0190 0191 0192 
#    1    4    1    4    2    3    1    3    2    4    2    4    2    3    2    3 
# 0193 0194 0195 0196 0197 0198 0199 0200 
#    1    3    2    3    2    4    1    4 

# Within cluster sum of squares by cluster:
# [1] 7.163253 5.866465 5.301650 4.059592
#  (between_SS / total_SS =  74.2 %)

# Available components:

# [1] "cluster"      "centers"      "totss"        "withinss"     "tot.withinss"
# [6] "betweenss"    "size"         "iter"         "ifault"


# Extract the "cluster" vector
print(shopping_cluster$cluster)
# 0001 0002 0003 0004 0005 0006 0007 0008 0009 0010 0011 0012 0013 0014 0015 0016 
#    4    4    2    3    3    3    2    3    1    3    1    3    2    3    1    4 
# 0017 0018 0019 0020 0021 0022 0023 0024 0025 0026 0027 0028 0029 0030 0031 0032 
#    2    4    1    3    1    4    2    4    2    4    2    4    2    3    1    3 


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
    mutate(Cluster = as.factor(shopping_cluster$cluster)) # Add cluster column

head(df_shopping_cluster)
#       Genre Age Annual_Income_kUSD Spending_Score_1_100 Cluster
# 0001   Male  19                 15                   39       4
# 0002   Male  21                 15                   81       4
# 0003 Female  20                 16                    6       2
# 0004 Female  23                 16                   77       3
# 0005 Female  31                 17                   40       3
# 0006 Female  22                 17                   76       3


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
# Min 19.00               19.0                 1.00
# Q1  40.00               46.0                11.75
# Q2  48.50               62.5                32.00
# Q3  59.25               78.0                46.25
# Max 70.00              137.0                60.00

# Column: Genre
# Male 
#   48 

# ----- Cluster 2 -----
#      Age Annual_Income_kUSD Spending_Score_1_100
# Min 20.0                 16                  5.0
# Q1  41.5                 41                 21.0
# Q2  49.0                 57                 39.0
# Q3  54.0                 74                 48.5
# Max 68.0                126                 59.0

# Column: Genre
# Female 
#     55 

# ----- Cluster 3 -----
#     Age Annual_Income_kUSD Spending_Score_1_100
# Min  18                 16                   29
# Q1   23                 39                   51
# Q2   30                 62                   73
# Q3   32                 78                   83
# Max  40                120                   99

# Column: Genre
# Female 
#     57 

# ----- Cluster 4 -----
#       Age Annual_Income_kUSD Spending_Score_1_100
# Min 18.00                 15                39.00
# Q1  21.75                 41                58.25
# Q2  28.00                 63                73.00
# Q3  33.25                 78                88.50
# Max 40.00                137                97.00

# Column: Genre
# Male 
#   40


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
    ncol = 3, nrow = if_else(length(multi_plot)%%3 == 0, num_vars_count%/%3, num_vars_count%/%3 + 1)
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
        text = "Shopping data K-Means Clustering", 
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
#      Genre       Age Annual_Income_kUSD Spending_Score_1_100
# 0107     0 0.9583333         0.56626506           0.53260870
# 0142     1 0.2500000         0.71084337           1.00000000
# 0072     0 0.5625000         0.39759036           0.44565217
# 0003     0 0.0000000         0.00000000           0.05434783
# 0064     0 0.7083333         0.37349398           0.63043478
# 0170     1 0.2500000         0.85542169           0.67391304
# 0019     1 0.6666667         0.08433735           0.30434783
# 0159     1 0.2916667         0.74698795           0.00000000
# 0172     1 0.1666667         0.85542169           0.80434783
# 0121     1 0.1458333         0.61445783           0.59782609
# 0109     1 1.0000000         0.56626506           0.45652174
# 0154     0 0.3750000         0.74698795           0.81521739
# 0157     1 0.3541667         0.74698795           0.00000000
# 0039     0 0.3333333         0.25301205           0.27173913
# 0149     0 0.2916667         0.74698795           0.22826087
# 0185     0 0.4375000         1.00000000           0.41304348
# 0117     0 0.8958333         0.59036145           0.45652174
# 0004     0 0.0625000         0.00000000           0.82608696
# 0010     0 0.2083333         0.03614458           0.77173913
# 0035     0 0.6041667         0.20481928           0.14130435


########################################
## Predict Cluster for the new inputs ##
########################################

# conda install -c conda-forge r-clue
# install.packages("clue")

library(clue)

cl_predict(
    object = shopping_cluster, # The clustering model
    newdata = df_new
)
# Class ids:
#  [1] 2 4 2 2 2 4 1 1 4 4 1 3 1 2 2 2 2 3 3 2