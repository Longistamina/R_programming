# Not all features (variables) are needed for Machine Learning
# => Select the best ones only (the ones that have significant impact on response variable)

# conda install -c conda-forge r-fselector
# install.packages("FSelector")

library(FSelector)
library(tidyverse)

df_boston_housing <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/BostonHousing.csv")

df_boston_housing <- df_boston_housing %>%
    mutate( # Convert categorical columns into factor-type
        CHAS = as.factor(CHAS),
        `CAT. MEDV` = as.factor(`CAT. MEDV`)
    )

str(df_boston_housing)
# tibble [506 × 14] (S3: tbl_df/tbl/data.frame)
#  $ CRIM     : num [1:506] 0.00632 0.02731 0.02729 0.03237 0.06905 ...
#  $ ZN       : num [1:506] 18 0 0 0 0 0 12.5 12.5 12.5 12.5 ...
#  $ INDUS    : num [1:506] 2.31 7.07 7.07 2.18 2.18 2.18 7.87 7.87 7.87 7.87 ...
#  $ CHAS     : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
#  $ NOX      : num [1:506] 0.538 0.469 0.469 0.458 0.458 0.458 0.524 0.524 0.524 0.524 ...
#  $ RM       : num [1:506] 6.58 6.42 7.18 7 7.15 ...
#  $ AGE      : num [1:506] 65.2 78.9 61.1 45.8 54.2 58.7 66.6 96.1 100 85.9 ...
#  $ DIS      : num [1:506] 4.09 4.97 4.97 6.06 6.06 ...
#  $ RAD      : num [1:506] 1 2 2 3 3 3 5 5 5 5 ...
#  $ TAX      : num [1:506] 296 242 242 222 222 222 311 311 311 311 ...
#  $ PTRATIO  : num [1:506] 15.3 17.8 17.8 18.7 18.7 18.7 15.2 15.2 15.2 15.2 ...
#  $ LSTAT    : num [1:506] 4.98 9.14 4.03 2.94 5.33 ...
#  $ MEDV     : num [1:506] 24 21.6 34.7 33.4 36.2 28.7 22.9 27.1 16.5 18.9 ...
#  $ CAT. MEDV: Factor w/ 2 levels "0","1": 1 1 2 2 2 1 1 1 1 1 ...


#-------------------------------------------------------------------------------------------------------------#
#------------------------------------ Quantitative Features --------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

########################################################
##                  REGRESSION task                   ##
########################################################

df_reg <- df_boston_housing %>%
    select_if(is.numeric) # Extract numeric columns only, ignore factor-type columnss

# If your ouput is a quantitative variable, and your inputs are also quantitative
# => Use pearson if all variables are normally distributed (use shapiro test to check)
# => Use spearman if not normally distributed

#----------------------
## Pearson
#----------------------
pearson_weights <- linear.correlation(
    formula = MEDV ~ ., # This means "MEDV" is the target variables, and the dot "." means using all other variables to predict "MEDV"
    data = df_reg
) %>% arrange(desc(.)) # Sort descending

print(pearson_weights) # HIGHER IS BETTER
#         attr_importance
# LSTAT         0.7376627
# RM            0.6953599
# PTRATIO       0.5077867
# INDUS         0.4837252
# TAX           0.4685359
# NOX           0.4273208
# CRIM          0.3883046
# RAD           0.3816262
# AGE           0.3769546
# ZN            0.3604453
# DIS           0.2499287


best_features <- cutoff.k(pearson_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "MEDV") # Create formula with selected features
                                                         # Can put this formula into lm(formula = ....)

print(best_formula)
# MEDV ~ LSTAT + RM + PTRATIO + INDUS + TAX
# <environment: 0x55df43377f48>


#----------------------
## Spearman
#----------------------
spearman_weights <- rank.correlation(
    formula = MEDV ~ ., # This means "MEDV" is the target variables, and the dot "." means using all other variables to predict "MEDV"
    data = df_reg
) %>% arrange(desc(.)) # Sort descending

print(spearman_weights) # HIGHER IS BETTER
#         attr_importance
# LSTAT         0.8529141
# RM            0.6335764
# INDUS         0.5782554
# NOX           0.5626088
# TAX           0.5624106
# CRIM          0.5588909
# PTRATIO       0.5559047
# AGE           0.5475617
# DIS           0.4458569
# ZN            0.4381790
# RAD           0.3467763


best_features <- cutoff.k(spearman_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "MEDV") # Create formula with selected features
                                                         # Can put this formula into lm(formula = ....)

print(best_formula)
# MEDV ~ LSTAT + RM + INDUS + NOX + TAX
# <environment: 0x55df43716568>


############################################################
##                  CLASSIFICATION task                   ##
############################################################

df_classif <- df_boston_housing %>%
    select(-CHAS, -MEDV) # Ensure that only one categorical target variable, and all others are quantitative

# If all variables are quantitative and the target variable is categorical
# => use random forest algorithm to calculate

rf_weights <- random.forest.importance(
    formula = `CAT. MEDV` ~ ., # This means "CAT. MEDV" is the target variables, and the dot "." means using all other variables to predict "CAT. MEDV"
    data = df_classif,
    importance.type = 2 # mean decrease in node impurity
) %>% arrange(desc(.))

print(rf_weights) # HIGHER IS BETTER
#         attr_importance
# RM            51.373356
# LSTAT         32.630336
# INDUS         12.112392
# PTRATIO        9.621087
# TAX            7.238430
# DIS            6.804547
# CRIM           5.037155
# ZN             4.160719
# AGE            4.156874
# NOX            3.943428
# RAD            2.235755


best_features <- cutoff.k(rf_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "`CAT. MEDV`") # Create formula with selected features
                                                                # Can put this formula into lm(formula = ....)

## NOTE: the "CAT. MEDV" has space character => MUST paste them like this "`CAT. MEDV`" ##

print(best_formula)
# `CAT. MEDV` ~ RM + LSTAT + INDUS + PTRATIO + TAX
# <environment: 0x55df436b78e8>


#------------------------------------------------------------------------------------------------------------#
#------------------------------------ Categorical Features --------------------------------------------------#
#------------------------------------------------------------------------------------------------------------#

df_binned <- df_boston_housing %>%
    mutate(
        across(
            where(is.numeric) & !`MEDV`, # Access all numeric variables except target variable `MEDV`
            ~as.factor(cut(
                x = ., # The satisfied quantitative variable
                breaks = 4, # Divide into 4 groups (lower to higher)
                labels = 0:3 # Set the labels for each group (0, 1, 2 and 3)
            ))
        )
    )

str(df_binned)
# tibble [506 × 14] (S3: tbl_df/tbl/data.frame)
#  $ CRIM     : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ ZN       : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ INDUS    : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 2 2 2 2 ...
#  $ CHAS     : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
#  $ NOX      : Factor w/ 4 levels "0","1","2","3": 2 1 1 1 1 1 2 2 2 2 ...
#  $ RM       : Factor w/ 4 levels "0","1","2","3": 3 3 3 3 3 3 2 3 2 2 ...
#  $ AGE      : Factor w/ 4 levels "0","1","2","3": 3 4 3 2 3 3 3 4 4 4 ...
#  $ DIS      : Factor w/ 4 levels "0","1","2","3": 2 2 2 2 2 2 2 2 2 2 ...
#  $ RAD      : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ TAX      : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ PTRATIO  : Factor w/ 4 levels "0","1","2","3": 2 3 3 3 3 3 2 2 2 2 ...
#  $ LSTAT    : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 2 2 4 2 ...
#  $ MEDV     : num [1:506] 24 21.6 34.7 33.4 36.2 28.7 22.9 27.1 16.5 18.9 ...
#  $ CAT. MEDV: Factor w/ 2 levels "0","1": 1 1 2 2 2 1 1 1 1 1 ...


########################################################
##                  REGRESSION task                   ##
########################################################

df_binned_reg <- df_binned %>%
    select(-`CAT. MEDV`) # Exclude the `CAT. MED` categorical target variable

# If your inputs are all categorical, but the output is quantitative
# => Use ANOVA F-statistic as weights for selection

fisher_weights <- df_binned_reg %>%
    summarise(
        across(
            where(is.factor),
            ~{
                x <- .
                summary(aov(`MEDV` ~ x))[[1]]["F value"][1,1] # Extract the F-statistic value from sumary(aov())
            }
        )
    ) %>% 
    pivot_longer( # Summarise return a wide dataframe -> use this to pivot to long dataframe
        cols = colnames(.),
        values_to = "attr_importance",
        names_to = "feature"
    ) %>%
    {# Set the feature names as row names (index)
        column_to_rownames(., var = "feature")
    } %>%
    arrange(desc(.)) # Sort descending


print(fisher_weights) # HIGHER IS BETTER
#         attr_importance
# RM           141.662535
# LSTAT        140.000478
# PTRATIO       62.775749
# INDUS         61.721923
# RAD           54.130585
# TAX           39.381385
# NOX           36.829867
# AGE           25.603411
# ZN            17.048078
# CHAS          15.971512
# CRIM          11.042862
# DIS            6.996054


best_features <- cutoff.k(fisher_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "MEDV") # Create formula with selected features
                                                          # Can put this formula into lm(formula = ....)

print(best_formula)
# MEDV ~ RM + LSTAT + PTRATIO + INDUS + RAD
# <environment: 0x55df48370408>


############################################################
##                  CLASSIFICATION task                   ##
############################################################

df_binned_classif <- df_binned %>%
    select(-`MEDV`) # Exclude the `MED` quantitative target variable

# If your inputs are all categorical, and the output is also categorical
# => Use Chi-Square statistic as weights for selection

chisq_weights <- chi.squared(
    formula = `CAT. MEDV` ~ ., # This means "CAT. MEDV" is the target variables, and the dot "." means using all other variables to predict "CAT. MEDV"
    data = df_binned_classif
) %>% arrange(desc(.))


print(chisq_weights) # HIGHER IS BETTER
#         attr_importance
# RM           0.59119858
# INDUS        0.44335459
# LSTAT        0.44298741
# PTRATIO      0.38862465
# ZN           0.32118977
# NOX          0.29472419
# TAX          0.24068132
# RAD          0.23993004
# AGE          0.18754531
# CHAS         0.10863115
# DIS          0.09376103
# CRIM         0.07798091


best_features <- cutoff.k(chisq_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "`CAT. MEDV`") # Create formula with selected features
                                                                # Can put this formula into lm(formula = ....)

## NOTE: the "CAT. MEDV" has space character => MUST paste them like this "`CAT. MEDV`" ##

print(best_formula)
# `CAT. MEDV` ~ RM + INDUS + LSTAT + PTRATIO + ZN
# <environment: 0x55df4796d4d8>



#-----------------------------------------------------------------------------------------------------------#
#------------------------------------ Mixed-type Features --------------------------------------------------#
#-----------------------------------------------------------------------------------------------------------#

df_mixed <- df_boston_housing %>%
    mutate(
        across(
            c(`CRIM`, `INDUS`, `AGE`, `TAX`), # Access these quantitative variables to convert to categorical
            ~as.factor(cut(
                x = ., # The satisfied quantitative variable
                breaks = 4, # Divide into 4 groups (lower to higher)
                labels = 0:3 # Set the labels for each group (0, 1, 2 and 3)
            ))
        )
    )

str(df_mixed)
# tibble [506 × 14] (S3: tbl_df/tbl/data.frame)
#  $ CRIM     : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ ZN       : num [1:506] 18 0 0 0 0 0 12.5 12.5 12.5 12.5 ...
#  $ INDUS    : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 2 2 2 2 ...
#  $ CHAS     : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
#  $ NOX      : num [1:506] 0.538 0.469 0.469 0.458 0.458 0.458 0.524 0.524 0.524 0.524 ...
#  $ RM       : num [1:506] 6.58 6.42 7.18 7 7.15 ...
#  $ AGE      : Factor w/ 4 levels "0","1","2","3": 3 4 3 2 3 3 3 4 4 4 ...
#  $ DIS      : num [1:506] 4.09 4.97 4.97 6.06 6.06 ...
#  $ RAD      : num [1:506] 1 2 2 3 3 3 5 5 5 5 ...
#  $ TAX      : Factor w/ 4 levels "0","1","2","3": 1 1 1 1 1 1 1 1 1 1 ...
#  $ PTRATIO  : num [1:506] 15.3 17.8 17.8 18.7 18.7 18.7 15.2 15.2 15.2 15.2 ...
#  $ LSTAT    : num [1:506] 4.98 9.14 4.03 2.94 5.33 ...
#  $ MEDV     : num [1:506] 24 21.6 34.7 33.4 36.2 28.7 22.9 27.1 16.5 18.9 ...
#  $ CAT. MEDV: Factor w/ 2 levels "0","1": 1 1 2 2 2 1 1 1 1 1 ...

## With this mixed-type features => use relief() or random.forest.importance()
## for both regression and classification task


########################################################
##                  REGRESSION task                   ##
########################################################

df_mixed_reg <- df_mixed %>%
    select(-`CAT. MEDV`) # Exclude the `CAT. MED` categorical target variable

#-------------------------
## Using relief() [RECOMMENDED]
#-------------------------
rl_weights <- relief(
    formula = `MEDV` ~ .,
    data = df_mixed_reg,
    neighbours.count = 5, # specifies how many nearest neighbors will be considered when calculating feature importance scores
    sample.size = min(50, nrow(df_mixed_reg)/2) # determines how many instances (rows) from your dataset will be randomly selected for iterative process
) %>% arrange(desc(.))


print(rl_weights)
#         attr_importance
# RM          0.063111193
# LSTAT       0.018429611
# NOX         0.013002604
# DIS         0.006960253
# TAX         0.001956598
# AGE         0.001246951
# INDUS       0.000000000
# CHAS        0.000000000
# RAD        -0.001499515
# CRIM       -0.001703152
# ZN         -0.002319329
# PTRATIO    -0.008148321


best_features <- cutoff.k(rl_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "MEDV") # Create formula with selected features
                                                          # Can put this formula into lm(formula = ....)

print(best_formula)
# MEDV ~ RM + LSTAT + NOX + DIS + TAX
# <environment: 0x55df43db9350>


#-------------------------
## Using random.forest.importance()
#-------------------------
rf_weights <- random.forest.importance(
    formula = `MEDV` ~ ., # This means "CAT. MEDV" is the target variables, and the dot "." means using all other variables to predict "CAT. MEDV"
    data = df_mixed_reg,
    importance.type = 2 # mean decrease in node impurity
) %>% arrange(desc(.))

print(rf_weights) # HIGHER IS BETTER
#         attr_importance
# RM           13890.9803
# LSTAT        13094.5969
# NOX           3599.5754
# DIS           3243.7819
# PTRATIO       2925.1207
# INDUS         2156.8324
# TAX            685.3324
# RAD            604.2202
# AGE            512.7413
# ZN             474.8940
# CHAS           318.4532
# CRIM           129.6349


best_features <- cutoff.k(rf_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "MEDV") # Create formula with selected features
                                                         # Can put this formula into lm(formula = ....)

print(best_formula)
# MEDV ~ RM + LSTAT + NOX + DIS + PTRATIO
# <environment: 0x55df3e772c88>


############################################################
##                  CLASSIFICATION task                   ##
############################################################

df_mixed_classif <- df_mixed %>%
    select(-`MEDV`) # Exclude the `MED` quantitative target variable


#-------------------------
## Using relief() [RECOMMENDED]
#-------------------------
rl_weights <- relief(
    formula = `CAT. MEDV` ~ .,
    data = df_mixed_classif,
    neighbours.count = 5, # specifies how many nearest neighbors will be considered when calculating feature importance scores
    sample.size = min(50, nrow(df_mixed_classif)/2) # determines how many instances (rows) from your dataset will be randomly selected for iterative process
) %>% arrange(desc(.))


print(rl_weights)
#         attr_importance
# INDUS       0.256000000
# CHAS        0.164000000
# LSTAT       0.113475717
# RM          0.088266718
# PTRATIO     0.064255319
# NOX         0.039613169
# DIS         0.038069092
# TAX         0.032000000
# ZN          0.023240000
# CRIM        0.020000000
# RAD         0.009043478
# AGE        -0.020000000


best_features <- cutoff.k(rl_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "`CAT. MEDV`") # Create formula with selected features
                                                                # Can put this formula into lm(formula = ....)

## NOTE: the "CAT. MEDV" has space character => MUST paste them like this "`CAT. MEDV`" ##

print(best_formula)
# `CAT. MEDV` ~ INDUS + CHAS + LSTAT + RM + PTRATIO
# <environment: 0x55df4764cd30>


#-------------------------
## Using random.forest.importance()
#-------------------------
rf_weights <- random.forest.importance(
    formula = `CAT. MEDV` ~ ., # This means "CAT. MEDV" is the target variables, and the dot "." means using all other variables to predict "CAT. MEDV"
    data = df_mixed_classif,
    importance.type = 2 # mean decrease in node impurity
) %>% arrange(desc(.))


print(rf_weights) # HIGHER IS BETTER
#         attr_importance
# RM          53.41197551
# LSTAT       34.15745457
# PTRATIO     13.60165195
# DIS          9.30736133
# NOX          6.65643620
# ZN           6.47954630
# INDUS        6.42508991
# RAD          3.35697963
# AGE          1.86540442
# TAX          1.35987468
# CHAS         1.06242728
# CRIM         0.00549751


best_features <- cutoff.k(rf_weights, 5) # Select top K features (example here K = 5)

best_formula <- as.simple.formula(best_features, "`CAT. MEDV`") # Create formula with selected features
                                                                # Can put this formula into lm(formula = ....)

## NOTE: the "CAT. MEDV" has space character => MUST paste them like this "`CAT. MEDV`" ##

print(best_formula)
# `CAT. MEDV` ~ RM + LSTAT + PTRATIO + DIS + NOX
# <environment: 0x55df48c9c0e8>