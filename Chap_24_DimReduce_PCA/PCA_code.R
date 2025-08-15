library(tidyverse)

df_marketing <- read_csv("Chap_24_DimReduce_PCA/data_chap_24/marketing_data.csv") %>%
    {
        clean_names <- gsub("\\.|\\s", "_", names(.))   # Replace "." and "space character" with underscore "_"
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

library(mice)

df_marketing_clean <- df_marketing %>%
    select(remain_cols) %>%
    {   
        mice( # train imputer
            data = .,
            m = 5, #  specifies how many complete datasets mice will create through multiple imputation
            method = "rf", # Apply "rf" (random forest) imputation algorithm for all columns (it can handle both quanti and categ)
            maxit = 5, # controls how many iteration cycles the algorithm runs when creating each imputed dataset
            seed = 42 # For reporducible output
        )
    } %>%
    {
        complete( # use imputer to impute missing values
            data = .,
            action = 4
        )
    }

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


#--------------------------------------------------------------------------------------------------#
#---------------------------------------- Running PCA ---------------------------------------------#
#--------------------------------------------------------------------------------------------------#

####################################################
## Running and create a PCA object using prcomp() ##
####################################################

pca_marketing <- prcomp(
    x = df_marketing_clean, # A dataframe or a matrix (variables are columns, and observations are rows)
    scale = TRUE # To demand prcomp() to perform scaling
)


############################################
## pca$x: Access the Principle Components ##
############################################

class(pca_marketing$x)
# [1] "matrix" "array" 

print(pca_marketing$x)
#                PC1          PC2         PC3         PC4          PC5
#   [1,]  4.51319372 -2.945179386 -1.06116249 -0.32042065  0.563857461
#   [2,]  3.66823411 -2.404617375 -1.54910797 -0.28710616 -0.555534116
#   [3,]  2.02256493 -2.392036398 -1.44016741 -0.82126445 -1.101567234
#   [4,]  3.30868804 -0.562809428  0.47370485  1.51311068 -0.090381092
#   [5,]  1.93744864 -2.302233295 -2.90718539 -2.17230104 -0.426314965

dim(pca_marketing$x)
# [1] 156  19
# The original data has 19 variables => resulted in 19 components as default

#---------
## Draw 2D PCA (using PC1 and PC2)
#---------
library(plotly)

pca_2D <- ggplot(
    data = as.data.frame(pca_marketing$x),
    mapping = aes(
        x = PC1,
        y = PC2
    )
) +
    geom_point(size = 5, shape = 21, stroke = 1.5, fill = "yellow") +
    ggtitle("PCA 2 Components visualization") +
        theme(
        legend.position = "right", # can set legend.postion = "none" to remove legend from the plot
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

ggplotly(pca_2D)

#---------
## Draw 3D PCA (using PC1, PC2 and PC3)
#---------
library(plotly)

pca_3D <- plot_ly( # Mapping data
    data = as.data.frame(pca_marketing$x),
    x = ~PC1, # draw PC1 on x-axis
    y = ~PC2, # draw PC2 on y-axis
    z = ~PC3 # draw PC3 on z-axis
) %>% 
  add_trace(
    type = "scatter3d", # draw 3D scatter plot
    mode = "markers", # show only the data points as discrete markers (such as dots or circles) at the specified coordinates
    marker = list(size = 6) # Customize the point size
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           # Dark gray background
    title = list(
        text = "PCA 3 Components visualization", # Customize plot title content
        font = list(color = "black", size = 30), # Customize plot title color and size
        x = 0.5,            # 1 = far right, 0 = far left
        y = 0.9            # 1 = top, 0 = bottom, 0.5 = middle
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "PC1", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "PC2", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      # black gridlines
            tickfont = list(color = 'rgb(46, 3, 89)'), # Color of tick values
            title = list( text = "PC3", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
)

pca_3D


##################################################################################
## pca$sdev: Access the Variation and var Percentage captured by each component ##
##################################################################################

#-------------
## Display the sdev of each component
#-------------

print(pca_marketing$sdev)
#  [1] 2.55537504 1.73492238 1.49532489 1.19301807 1.10872182 0.96735227
#  [7] 0.90822068 0.81587247 0.67344398 0.64414712 0.61011757 0.53570313
# [13] 0.47658972 0.37496994 0.32714994 0.27043525 0.20442998 0.14965844
# [19] 0.07417227

#-------------
## Display the variation of each component
#-------------

print(pca_marketing$sdev^2)
#  [1] 6.529941601 3.009955648 2.235996526 1.423292125 1.229264081 0.935770407
#  [7] 0.824864812 0.665647891 0.453526793 0.414925516 0.372243449 0.286977839
# [13] 0.227137761 0.140602455 0.107027085 0.073135223 0.041791616 0.022397648
# [19] 0.005501525

#-------------
## Calculate variation percentage
#-------------

pca_var_per <- pca_marketing$sdev^2 / sum(pca_marketing$sdev^2)
pca_var_per <- round(pca_var_per, 2)
#  [1] 0.34 0.16 0.12 0.07 0.06 0.05 0.04 0.04 0.02 0.02 0.02 0.02 0.01 0.01 0.01
# [16] 0.00 0.00 0.00 0.00

print(pca_var_per)
## NOTE: the first component always captures the biggest variation or percentage (meaning it holds the most information)

#----------
## Use barplot to visualize the variation percentage
#----------

pca_var_per_barplot <- ggplot(
    mapping = aes(
        x = as.factor(1:length(pca_var_per)),      # first categorical variable
        y = pca_var_per         # the target quantitative dependent variable
    )
) +
    geom_bar(
        stat = "identity",  # this tells ggplot to use the values in alive_count for y-axis rather than counting rows
        fill = "#5e0f0f", # set fill
        color = "black"   # set border color
    ) +
    ggtitle("PCA Variation Percentage") +
    xlab("Principle Component") +
    ylab("Variation Percentage") +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

pca_var_per_barplot


############################################
## pca$rotation: access the eigen vecotrs ##
############################################

pca_marketing$rotation %>%
    {as.data.frame(.)} %>%
    arrange(desc(.)) # Sort the values decreasingly
#                                    PC1         PC2          PC3          PC4
# Shelf_share                0.350230096 -0.05860468 -0.230526541 -0.015547966
# Total_cm_shelf             0.327892312 -0.14770637 -0.265994164  0.003876434
# Market_Share               0.272804279 -0.05295805  0.148017057  0.373409051
# Share_of_Ean_Weigh         0.265523418 -0.21579058 -0.123107305  0.174515741
# Promo_Vol_Share            0.203046488 -0.15159634  0.387013979  0.232802726
# Promo_vol_sh_index_vs_PLB  0.202514993 -0.17408770  0.370623798  0.089598472
# week                       0.128315052 -0.04430847  0.298818642 -0.189788101
# Non-Promo_Price_per_kg     0.003027839 -0.54507136 -0.043832351 -0.024121467
# Share_of_spend            -0.001746787 -0.07018534 -0.048208299  0.475347361
# Total_Weigh               -0.111288644 -0.06256117  0.107139833  0.471352875
# Spontaneous               -0.126464929  0.11048146 -0.369406203  0.192694284
# Av_Price_per_kg           -0.146952357 -0.42772865 -0.288954291 -0.156253520
# Aided                     -0.149927047  0.14519656 -0.129912110  0.399495670
# Top_of_mind               -0.196324353  0.05633427 -0.236989381  0.207410090
# Penetration               -0.200345277  0.21172585  0.320962574 -0.067988760
# Non_promo_price_vs_PLB    -0.220914741 -0.40998931  0.156534847 -0.008988581
# Avg_price_vs_PLB          -0.303456686 -0.32723025 -0.006488409 -0.030953752
# Competitor                -0.319026878 -0.15640022  0.092620857  0.061706663
# Year                      -0.363844626  0.01763559  0.133206603  0.096265579


# If the values are positive => push the observation towards the positive side of the graph
# If the values are negative => push the observation towards the negative side of the graph