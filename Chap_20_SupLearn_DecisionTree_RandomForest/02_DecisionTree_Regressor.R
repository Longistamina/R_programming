library(tidyverse)

options(width = 200)

df_life_expect <- read_csv("Chap_20_SupLearn_DecisionTree_RandomForest/data_chap_20/life_expectancy.csv") %>%
    filter(Year == 2015) %>%
    select(-Year) %>%
    mutate(Status = as.factor(Status)) %>%
    {
        column_to_rownames(., var = "Country")
    }

str(df_life_expect)
# 'data.frame':   183 obs. of  20 variables:
#  $ Status                         : Factor w/ 2 levels "Developed","Developing": 2 2 2 2 2 2 2 1 1 2 ...
#  $ Life expectancy                : num  65 77.8 75.6 52.4 76.4 76.3 74.8 82.8 81.5 72.7 ...
#  $ Adult Mortality                : num  263 74 19 335 13 116 118 59 65 118 ...
#  $ infant deaths                  : num  62 0 21 66 0 8 1 1 0 5 ...
#  $ Alcohol                        : num  0.01 4.6 NA NA NA NA NA NA NA NA ...
#  $ percentage expenditure         : num  71.3 365 0 0 0 ...
#  $ Hepatitis B                    : num  65 99 95 64 99 94 94 93 93 96 ...
#  $ Measles                        : num  1154 0 63 118 0 ...
#  $ BMI                            : num  19.1 58 59.5 23.3 47.7 62.8 54.9 66.6 57.6 52.5 ...
#  $ under-five deaths              : num  83 0 24 98 0 9 1 1 0 6 ...
#  $ Polio                          : num  6 99 95 7 86 93 96 93 93 98 ...
#  $ Total expenditure              : num  8.16 6 NA NA NA NA NA NA NA NA ...
#  $ Diphtheria                     : num  65 99 95 64 99 94 94 93 93 96 ...
#  $ HIV/AIDS                       : num  0.1 0.1 0.1 1.9 0.2 0.1 0.1 0.1 0.1 0.1 ...
#  $ GDP                            : num  584 3954 4133 3696 13567 ...
#  $ Population                     : num  33736494 28873 39871528 2785935 NA ...
#  $ thinness  1-19 years           : num  17.2 1.2 6 8.3 3.3 1 2.1 0.6 1.9 2.8 ...
#  $ thinness 5-9 years             : num  17.3 1.3 5.8 8.2 3.3 0.9 2.2 0.6 2.1 2.9 ...
#  $ Income composition of resources: num  0.479 0.762 0.743 0.531 0.784 0.826 0.741 0.937 0.892 0.758 ...
#  $ Schooling                      : num  10.1 14.2 14.4 11.4 13.9 17.3 12.7 20.4 15.9 12.7 ...


head(df_life_expect)
#                         Status Life expectancy Adult Mortality infant deaths
# Afghanistan         Developing            65.0             263            62
# Albania             Developing            77.8              74             0
# Algeria             Developing            75.6              19            21
# Angola              Developing            52.4             335            66
# Antigua and Barbuda Developing            76.4              13             0
# Argentina           Developing            76.3             116             8


#----------------------------------------------------------------------------------------------------------------------#
#--------------------------------------------- Preprocessing ----------------------------------------------------------#
#----------------------------------------------------------------------------------------------------------------------#

#####################
## NA values check ##
#####################

df_life_expect %>%
    summarise(
        across(
            everything(),
            ~sum(is.na(.))
        )
    ) %>%
    {t(.)} # transpose dataframe

# Status                             0
# Life expectancy                    0
# Adult Mortality                    0
# infant deaths                      0
# Alcohol                          177
# percentage expenditure             0
# Hepatitis B                        9
# Measles                            0
# BMI                                2
# under-five deaths                  0
# Polio                              0
# Total expenditure                181
# Diphtheria                         0
# HIV/AIDS                           0
# GDP                               29
# Population                        41
# thinness  1-19 years               2
# thinness 5-9 years                 2
# Income composition of resources   10
# Schooling                         10


########################
## NA values handling ##
########################

# Remove columns that have too many NA
df_clean <- select(df_life_expect, -Alcohol, -`Total expenditure`)

# Impute using mice
library(mice)

df_clean <- df_clean %>%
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


########################
## Train - Test split ##
########################

set.seed(42)
train_index <- sample(1:nrow(df_clean), size = 0.7*nrow(df_clean))

train_data <- df_clean[train_index, ]
test_data <- df_clean[-train_index, ]


#-----------------------------------------------------------------------------------------------------------#
#-------------------------- Build, Visualize and Evaluate a Tree Regressor ---------------------------------#
#-----------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-rpart
# install.packages("rpart")
library(rpart)

###########
## Build ##
###########

tree_regressor <- rpart(
    formula = `Life expectancy` ~ ., # "." means use all other variables to predict species
    data = train_data,
    method = "anova", # To select and build tree regressor
    control = rpart.control(
        minsplit = 10, # the minimum number of observations that must exist in a node in order for a split to be attempted
        minbucket = 4, # the minimum number of observations in any terminal <leaf> node
        maxdepth = 5 # the maximum depth of any node of the final tree, with the root node counted as depth 0
    )
)

################################################
## Display the tree information and structure ##
################################################

print(tree_regressor)
# node), split, n, deviance, yval
#       * denotes terminal node

#  1) root 128 8415.57700 71.86328  
#    2) Income composition of resources< 0.6045 39  883.67740 61.88205  
#      4) HIV/AIDS>=0.45 25  408.74000 59.48000  
#        8) Population< 3484138 18  225.93780 57.88889  
#         16) Adult Mortality>=300 8   63.51500 54.92500 *
#         17) Adult Mortality< 300 10   35.92400 60.26000 *
#        9) Population>=3484138 7   20.05429 63.57143 *
#      5) HIV/AIDS< 0.45 14   73.10857 66.17143 *
#    3) Income composition of resources>=0.6045 89 1943.94800 76.23708  
#      6) Income composition of resources< 0.8525 66  906.69170 74.31667  
#       12) Adult Mortality>=156.5 19  210.95160 70.22105  
#         24) Schooling< 13.4 10   68.16100 68.13000 *
#         25) Schooling>=13.4 9   50.48222 72.54444 *
#       13) Adult Mortality< 156.5 47  248.19400 75.97234 *
#      7) Income composition of resources>=0.8525 23   95.37739 81.74783 *



# 2) Income composition of resources< 0.6045 39  883.67740 61.88205
# MEANING:
    # If Income composition of resources is less than 0.6045, observations fall into node 2.

    # There are 39 such observations here, 
    # and the deviance has dropped significantly to 883.68, meaning the model fit is improved.

    # The predicted value at this node is 61.88.


###########################################
##          Visualize the tree           ##
###########################################

# conda install -c conda-forge r-rpart.plot
# install.packages("rpart.plot")

library(rpart.plot)

prp(
    tree_regressor,
    type = 2, # Label all nodes, not just leaves, and draw the split labels below the node labels
    extra = "auto", # Automatically select a value based on the model type
    nn = TRUE, # Display the node numbers
    branch = 1, # squared shoulder branch (set 0 for V-shape branch)
    yesno = 2, # write "yes" or "no" at all splits (0: don't write; 1: write at the top)
    varlen = 0 # use fullname
)


# Refer to the pdf file "Ploting_a_Tree_with_prp.234140400.pdf" for more customization


####################################
## Predict new value on test_data ##
####################################

pred_value <- predict(
    object = tree_regressor,
    newdata = test_data
)

result_compare <- data.frame(
    test_value = test_data$`Life expectancy`,
    predict_value = pred_value
)

options(width = 200) # Expand the display area
print(result_compare[1:10, ])

#            test_value predict_value
# Armenia          74.8      75.97234
# Australia        82.8      81.74783
# Azerbaijan       72.7      75.97234
# Bahamas          76.1      75.97234
# Bahrain          76.9      75.97234
# Belarus          72.3      72.54444
# Belize           71.0      68.13000
# Bhutan           69.8      60.26000
# Botswana         65.7      68.13000
# Brazil           75.0      75.97234


############################
## Calculate RMSE on Test ##
############################

result_compare %>%
    summarise(
        RMSE = sqrt(mean(sum((test_value - predict_value)^2)))
    )

#     RMSE
# 25.34613


####################################################
## Evaluate using test_value = predict_value plot ##
####################################################

library(plotly)

ggplot_regressor <- ggplot() +
    geom_point(
        data = result_compare,
        mapping = aes(x = test_value, y = predict_value),
        size = 3,
        alpha = 0.7,
        color = "#253494"
    ) + 
    geom_abline( # Reference line
        slope = 1,
        intercept = 0,
        color = "#af1212",
        linetype = "dashed", 
        size = 1.5
    ) +
    ggtitle("True ~ Predict") +
    xlab("True") +
    ylab("Predict") +
    theme(
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold")
    )

options(browser = "xdg-open")
ggplotly(ggplot_regressor)

# The nearer the reference line the points lie, the better the model