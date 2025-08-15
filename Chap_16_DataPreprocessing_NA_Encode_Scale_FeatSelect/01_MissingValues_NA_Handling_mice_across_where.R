library(tidyverse)

df_missing <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/raw_missing_data.csv") 

print(df_missing)
#    Country   Age Salary Purchased
#    <chr>   <dbl>  <dbl> <chr>    
#  1 France     44  72000 No       
#  2 Spain      27  48000 Yes      
#  3 Germany    30  54000 No       
#  4 Spain      38  61000 No       
#  5 Germany    40     NA Yes      
#  6 France     35  58000 Yes      
#  7 Spain      NA  52000 No       
#  8 France     48  79000 Yes      
#  9 Germany    50  83000 No       
# 10 France     37  67000 Yes  


#-----------------------------------------------------------------------------#
#----------------------- Check and Count missing data ------------------------#
#-----------------------------------------------------------------------------#

##############
## Method 1 ##
##############

na_counts <- colSums(is.na(df_missing))
print(na_counts)
#  Country       Age    Salary Purchased 
#        0         1         1         0 


##############
## Method 2 ##
##############

df_missing %>% 
    summarise(
        across(
            everything(), 
            ~ sum(is.na(.))
        )
    ) %>%
    {t(.)} # transpose dataframe

# Country      0
# Age          1
# Salary       1
# Purchased    0


#--------------------------------------------------------------------#
#----------------------- Remove missing data ------------------------#
#--------------------------------------------------------------------#

df_clean <- na.omit(df_missing)

print(df_clean)
#   Country   Age Salary Purchased
#   <chr>   <dbl>  <dbl> <chr>    
# 1 France     44  72000 No       
# 2 Spain      27  48000 Yes      
# 3 Germany    30  54000 No       
# 4 Spain      38  61000 No       
# 5 France     35  58000 Yes      
# 6 France     48  79000 Yes      
# 7 Germany    50  83000 No       
# 8 France     37  67000 Yes  


#-------------------------------------------------------------------------------------------------#
#-------------------------- Remove columns that has too much missing data ------------------------#
#-------------------------------------------------------------------------------------------------#

df_marketing <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/marketing_data.csv") %>%
    {
        clean_names <- gsub("\\.|\\s", "_", names(.))   # Replace "." and "space character" with underscore "_"
        names(.) <- clean_names
        .
    }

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


# Select remain_cols from original data
df_marketing <- df_marketing %>%
    select(remain_cols)

str(df_marketing)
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
#  $ Share_of_spend           : num [1:156] NA NA NA NA NA NA NA NA NA NA ...


#-------------------------------------------------------------------------------------------------#
#-------------------------------------- Impute missing data --------------------------------------#
#-------------------------------------------------------------------------------------------------#

# Remove missing data is not always a proper way to handle them
# Sometime, it can cause the lost of important information in other fields/columns
# ==> use IMPUTE method to extrapolate missing data from existed ones

# conda install -c conda-forge r-mice
# install.packages("mice")

library(mice) # use library mice for imputing task

data(nhanes) # use nhanes data from mice for demo

df_missing <- nhanes %>%
    mutate(hyp = ifelse(hyp == 1, 0, 1)) %>% # recode hyp 1 -> 0 (no hyp), 2 -> 1 (has hyp)
    mutate(hyp = as.factor(hyp))

str(df_missing)
# 'data.frame':   25 obs. of  4 variables:
#  $ age: num  1 2 1 3 1 3 1 1 2 2 ...
#  $ bmi: num  NA 22.7 NA NA 20.4 NA 22.5 30.1 22 NA ...
#  $ hyp: Factor w/ 2 levels "0","1": NA 1 1 NA 1 NA 1 1 1 NA ...
#  $ chl: num  NA 187 187 NA 113 184 118 187 238 NA ...

df_missing %>% summarise(across(everything(), ~sum(is.na(.)))) # Check for the number of NA values
#   age bmi hyp chl
# 1   0   9   8  10


#########################################################################
## Replace missing data with MEAN or MEDIAN for quantitative variables ##
#########################################################################

#---------------------------
## Check for normality of quantitiative variable
#---------------------------

# conda install -c conda-forge r-rstatix
# install.packages("rstatix")
library(rstatix)

shapiro_test(
    data = df_missing,
    vars = colnames(select_if(df_missing, is.numeric))
)
#   variable statistic         p
#   <chr>        <dbl>     <dbl>
# 1 age          0.763 0.0000589
# 2 bmi          0.960 0.664    
# 3 chl          0.932 0.288    

## bmi and chl are normally distributed => replace NA with MEAN
## age are NOT normally distributed     => replace NA with MEDIAN


#---------------------------
## Replace with mean (for variables with normality)
#---------------------------
df_clean <- df_missing %>%
    mutate(across(
        where(is.numeric) & !age,  # access the numeric column but bypass "age"
        ~ifelse(is.na(.), mean(., na.rm = TRUE), .) # replace NA with mean
    ))

str(df_clean)
#  $ age: num  1 2 1 3 1 3 1 1 2 2 ...
#  $ bmi: num  26.6 22.7 26.6 26.6 20.4 ...
#  $ hyp: Factor w/ 2 levels "0","1": NA 2 2 NA 2 NA 2 2 2 NA ...
#  $ chl: num  191 187 187 191 113 ...


#---------------------------
## Replace with median (for variables without normality)
#---------------------------
df_clean <- df_missing %>%
    mutate(across(
        where(is.numeric) & age,  # access the numeric named "age"
        ~ifelse(is.na(.), median(., na.rm = TRUE), .) # replace NA with median
    ))

str(df_clean)
# 'data.frame':   25 obs. of  4 variables:
#  $ age: num  1 2 1 3 1 3 1 1 2 2 ...
#  $ bmi: num  NA 22.7 NA NA 20.4 NA 22.5 30.1 22 NA ...
#  $ hyp: Factor w/ 2 levels "0","1": NA 2 2 NA 2 NA 2 2 2 NA ...
#  $ chl: num  NA 187 187 NA 113 184 118 187 238 NA ...


#################################################################################
##                Impute missing values using library(mice)                    ##
#################################################################################

library(mice)

#---------------------------
## Apply different methods for different variables
#---------------------------
impute_mix <- mice( # train imputer
    data = df_missing,
    m = 5, #  specifies how many complete datasets mice will create through multiple imputation
    method = c("", "norm", "logreg", "norm"), # Skip the 1st column (no NA),
                                              # apply "norm" Bayesian Linear Regression for "bmi" and "chl" (quantitative)
                                              # apply "logreg" Logistic Regression for "hyp" (categorical)
    maxit = 5, # controls how many iteration cycles the algorithm runs when creating each imputed dataset
    seed = 42 # For reporducible output
)


# Display impute_norm summary
summary(impute_mix) 


# Retrieve the 2nd imputed dataset as clean dataset
df_clean <- complete(data = impute_mix, action = 2)
str(df_clean)
#  $ age: num  1 2 1 3 1 3 1 1 2 2 ...
#  $ bmi: num  33.1 22.7 31.9 13.4 20.4 ...
#  $ hyp: Factor w/ 2 levels "0","1": 2 2 2 2 2 1 2 2 2 2 ...
#  $ chl: num  116 187 187 184 113 ...


# Check the number of NA after "cleaning"
print(colSums(is.na(df_clean)))
# age bmi hyp chl 
#   0   0   0   0 


#----------------------------------
## Apply one method that can handle both categorical and quantitative variables
#----------------------------------

impute_rf <- mice( # train imputer
    data = df_missing,
    m = 5, #  specifies how many complete datasets mice will create through multiple imputation
    method = "rf", # Apply "rf" (random forest) imputation algorithm for all columns (it can handle both quanti and categ)
    maxit = 5, # controls how many iteration cycles the algorithm runs when creating each imputed dataset
    seed = 42 # For reporducible output
)


# Display impute_norm summary
summary(impute_rf) 


# Retrieve the 4th imputed dataset as clean dataset
df_clean <- complete(data = impute_rf, action = 4) 
str(df_clean)
# 'data.frame':   25 obs. of  4 variables:
#  $ age: num  1 2 1 3 1 3 1 1 2 2 ...
#  $ bmi: num  22.5 22.7 27.4 24.9 20.4 24.9 22.5 30.1 22 25.5 ...
#  $ hyp: Factor w/ 2 levels "0","1": 2 2 2 2 2 2 2 2 2 1 ...
#  $ chl: num  229 187 187 184 113 184 118 187 238 284 ...


# Check the number of NA after "cleaning"
print(colSums(is.na(df_clean)))
# age bmi hyp chl 
#   0   0   0   0 


#------------------------------------
## Clean version with %>%
#------------------------------------

df_clean <- df_missing %>%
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

# Check the number of NA after "cleaning"
print(colSums(is.na(df_clean)))
# age bmi hyp chl 
#   0   0   0   0 