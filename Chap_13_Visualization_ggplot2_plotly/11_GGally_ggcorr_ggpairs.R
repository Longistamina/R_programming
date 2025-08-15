# https://colorbrewer2.org/#

# install.packages("GGally")
# conda install -c conda-forge r-ggally

# GGally package offers ggpairs() and ggcorr(),
# which help draw a scatterplot matrices to visualize multivariate correlation

library(tidyverse)
library(GGally)
library(ggthemes)

data(iris)


#----------------------------------------------#
#------------------ ggcorr() ------------------#
#----------------------------------------------#

# ggcorr() helps draw a correlation matrix, which is very useful for bivariate continuous analysis

# Basic correlation matrix
ggcorr(data = iris)


###################################
## Customized correlation matrix ##
###################################

ggcorr(
    data = iris,
    method = c("pairwise", "pearson"),   # Correlation method (alternatives: "spearman", "kendall")
    label = TRUE,                        # Show correlation values
    label_size = 8,                      # Size of correlation labels (the correlation value in the boxes)
    label_round = 2,                     # Round to 2 decimal places
    label_alpha = 0.8,                   # Label transparency
    hjust = 0.85,                        # Horizontal adjustment of labels
    size = 8,                           # Size of the variable names on the diagonal (like Sepal.Length, Sepal.Width, ...)
    layout.exp = 1,                      # Layout expansion factor
    low = "#F21A00",                     # Color for negative correlations
    mid = "#EEEEEE",                     # Color for zero correlation
    high = "#3B9AB2",                    # Color for positive correlations
    midpoint = 0,                        # Value to be mapped to mid color
    limits = c(-1, 1)                    # Value limits
) + 
theme_gray(base_size = 16) +
labs(title = "Correlation Matrix for Iris Dataset",
    subtitle = "Pearson correlation coefficients") +
theme(
    plot.title = element_text(size = 30, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 25, face = "italic", hjust = 0.5),
    legend.title = element_text(size = 20)
)

#------------------------------------------------------#
#--------------------- ggpairs() ----------------------#
#------------------------------------------------------#

# ggpairs() draws a matrix of different plots
# The upper and lower are for bivariate visualization
# The diagonal is for univariate visualization
# Can set different metrics used in upper and lower to yield more informative plot

# upper = list(continuous = "cor", combo = "box_no_facet", discrete = "count", na = "na"),
# lower = list(continuous = "points", combo = "facethist", discrete = "facetbar", na = "na")
# diag = list(continuous = "densityDiag", discrete = "barDiag", na = "naDiag")

# continuous: This option is used when both X and Y are continuous.
# discrete: This option is used when both X and Y are discrete.
# combo: This option is used for either continuous X and categorical Y data 
#        or categorical X and continuous Y data.

# 'upper' and 'lower' can contain all three options
# but 'diag' can contain only 2: continuous or discrete

# barDiag: histogram
# densityDiag: kde density

# "cor" is correlation, with 3 methods: method = "pearson", method = "spearman", method = "kendall" (default is pearson)


#####################################
## Scatter matrix without grouping ##
#####################################

ggpairs(
    data = iris,
    columns = 1:4, # specify columns used for drawing (ignore Species column)
    columnLabels = c("sepal length", "sepal width", "petal length", "petal width"), # change column/variable labels
    upper = list(continuous = wrap("cor", method = "kendall", color = "blue", size = 5)), # customize color, size and method for correlation metric
    diag = list(continuous = wrap("densityDiag", fill = "darkgreen", alpha = 0.5)), # customize color and opacity for the density
    lower = list(continuous = wrap("points", color = "red"))
) + 
theme_gray(base_size = 16) +
theme(
    # Adjust the size and style of the variable names
    strip.text = element_text(size = 20, face = "bold"),
    strip.background = element_rect(fill = "lightgray", color = "black"),
)


#####################################################
## Scatter matrix with grouping variable (Species) ##
#####################################################

ggpairs(
    data = iris,
    columns = 1:4, # Specify which columns to include in the matrix
    mapping = aes(color = Species), # Specify grouping categorical variable as Species
    columnLabels = c("sepal length", "sepal width", "petal length", "petal width"),
    upper = list(continuous = wrap("cor", size = 8, face = "bold")),
    diag = list(continuous = wrap("densityDiag", alpha = 0.5))
) +
theme_gray(base_size = 16) +
theme(
    # Adjust the size and style of the variable names
    strip.text = element_text(size = 20, face = "bold"),
    strip.background = element_rect(fill = "lightgray", color = "black"),
)