library(tidyverse)

options(width = 200)

df_life_expect <- read_csv("Chap_20_SupLearn_DecisionTree_RandomForest/data_chap_20/life_expectancy.csv") %>%
    filter(Year == 2015) %>%
    select(-Year) %>%
    mutate(Status = as.factor(Status)) %>%
    {
        column_to_rownames(., var = "Country")
    } %>%
    {
        # Clean names with make.names then replace '.' with '_'
        clean_names <- make.names(names(.))
        clean_names <- gsub("\\.", "_", clean_names)
        names(.) <- clean_names # Apply clean_names to dataframe column names
        . # return modified dataframe
    }

str(df_life_expect)
# 'data.frame':   183 obs. of  20 variables:
#  $ Status                         : Factor w/ 2 levels "Developed","Developing": 2 2 2 2 2 2 2 1 1 2 ...
#  $ Life_expectancy                : num  65 77.8 75.6 52.4 76.4 76.3 74.8 82.8 81.5 72.7 ...
#  $ Adult_Mortality                : num  263 74 19 335 13 116 118 59 65 118 ...
#  $ infant_deaths                  : num  62 0 21 66 0 8 1 1 0 5 ...
#  $ Alcohol                        : num  0.01 4.6 NA NA NA NA NA NA NA NA ...
#  $ percentage_expenditure         : num  71.3 365 0 0 0 ...
#  $ Hepatitis_B                    : num  65 99 95 64 99 94 94 93 93 96 ...
#  $ Measles                        : num  1154 0 63 118 0 ...
#  $ BMI                            : num  19.1 58 59.5 23.3 47.7 62.8 54.9 66.6 57.6 52.5 ...
#  $ under_five_deaths              : num  83 0 24 98 0 9 1 1 0 6 ...
#  $ Polio                          : num  6 99 95 7 86 93 96 93 93 98 ...
#  $ Total_expenditure              : num  8.16 6 NA NA NA NA NA NA NA NA ...
#  $ Diphtheria                     : num  65 99 95 64 99 94 94 93 93 96 ...
#  $ HIV_AIDS                       : num  0.1 0.1 0.1 1.9 0.2 0.1 0.1 0.1 0.1 0.1 ...
#  $ GDP                            : num  584 3954 4133 3696 13567 ...
#  $ Population                     : num  33736494 28873 39871528 2785935 NA ...
#  $ thinness__1_19_years           : num  17.2 1.2 6 8.3 3.3 1 2.1 0.6 1.9 2.8 ...
#  $ thinness_5_9_years             : num  17.3 1.3 5.8 8.2 3.3 0.9 2.2 0.6 2.1 2.9 ...
#  $ Income_composition_of_resources: num  0.479 0.762 0.743 0.531 0.784 0.826 0.741 0.937 0.892 0.758 ...
#  $ Schooling                      : num  10.1 14.2 14.4 11.4 13.9 17.3 12.7 20.4 15.9 12.7 ...


head(df_life_expect)
#                            GDP Population thinness__1_19_years thinness_5_9_years Income_composition_of_resources Schooling
# Afghanistan           584.2592   33736494                 17.2               17.3                           0.479      10.1
# Albania              3954.2278      28873                  1.2                1.3                           0.762      14.2
# Algeria              4132.7629   39871528                  6.0                5.8                           0.743      14.4
# Angola               3695.7937    2785935                  8.3                8.2                           0.531      11.4
# Antigua and Barbuda 13566.9541         NA                  3.3                3.3                           0.784      13.9
# Argentina           13467.1236   43417765                  1.0                0.9                           0.826      17.3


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
# Life_expectancy                    0
# Adult_Mortality                    0
# infant_deaths                      0
# Alcohol                          177
# percentage_expenditure             0
# Hepatitis_B                        9
# Measles                            0
# BMI                                2
# under_five_deaths                  0
# Polio                              0
# Total_expenditure                181
# Diphtheria                         0
# HIV_AIDS                           0
# GDP                               29
# Population                        41
# thinness__1_19_years               2
# thinness_5_9_years                 2
# Income_composition_of_resources   10
# Schooling                         10


########################
## NA values handling ##
########################

# Remove columns that have too many NA
df_clean <- select(df_life_expect, -Alcohol, -`Total_expenditure`)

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


#---------------------------------------------------------------------------------------------------------------------#
#-------------------------------------- Build and Evaluate a Forest Regressor ----------------------------------------#
#---------------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-randomforest
# install.packages("randomForest")

library(randomForest)

###########
## Build ##
###########

forest_regressor <- randomForest(
    formula = `Life_expectancy` ~ ., # "." means use all other features to predict
    data = train_data,
    ntree = 200, # number of trees grown
    type = "regression", # Build a classification forest
    nodesize = nrow(train_data)/20 # Minimum size of terminal nodes
)


####################################
## Display the forest information ##
####################################

print(forest_regressor)
#                Type of random forest: regression
#                      Number of trees: 200
# No. of variables tried at each split: 5

#           Mean of squared residuals: 6.540188
#                     % Var explained: 90.05

## %Var explained = 90.05 means the accuracy is 90.05% (approximately)


####################################
## Predict new value on test_data ##
####################################

pred_value <- predict(
    object = forest_regressor,
    newdata = test_data
)

result_compare <- data.frame(
    test_value = test_data$`Life_expectancy`,
    predict_value = pred_value
)

options(width = 200) # Expand the display area
print(result_compare[1:10, ])

#            test_value predict_value
# Armenia          74.8      75.47176
# Australia        82.8      82.55313
# Azerbaijan       72.7      74.49010
# Bahamas          76.1      74.44929
# Bahrain          76.9      76.15311
# Belarus          72.3      73.72620
# Belize           71.0      72.15634
# Bhutan           69.8      67.51299
# Botswana         65.7      67.48053
# Brazil           75.0      74.48373


############################
## Calculate RMSE on Test ##
############################

result_compare %>%
    summarise(
        RMSE = sqrt(mean(sum((test_value - predict_value)^2)))
    )

#     RMSE
# 17.39214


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
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold"),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold"),
        axis.text.y = element_text(size = 15, face = "bold")
    )


options(browser = "xdg-open")
ggplotly(ggplot_regressor)

# The nearer the reference line the points lie, the better the model