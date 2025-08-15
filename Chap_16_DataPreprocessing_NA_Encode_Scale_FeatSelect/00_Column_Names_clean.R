options(width = 100)

library(tidyverse)

df_life_expect <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/life_expectancy.csv") %>%
    filter(Year == 2015)

colnames(df_life_expect)

#  [1] "Country"                         "Year"                           
#  [3] "Status"                          "Life expectancy"                
#  [5] "Adult Mortality"                 "infant deaths"                  
#  [7] "Alcohol"                         "percentage expenditure"         
#  [9] "Hepatitis B"                     "Measles"                        
# [11] "BMI"                             "under-five deaths"              
# [13] "Polio"                           "Total expenditure"              
# [15] "Diphtheria"                      "HIV/AIDS"                       
# [17] "GDP"                             "Population"                     
# [19] "thinness  1-19 years"            "thinness 5-9 years"             
# [21] "Income composition of resources" "Schooling"   


## There are many columns having the space character " " in its name => Can make the model confused


#----------------------------------------------------------------------------------------------------------------------------------------#
#----------------------------------- Use make.names() and gsub() to "clean" column names ------------------------------------------------#
#----------------------------------------------------------------------------------------------------------------------------------------#

# Clean names with make.names then replace '.' with '_'
df_clean_column <- df_life_expect %>%
    {
        clean_names <- make.names(names(.)) # "Hepatitis B" => "Hepatitis.B"
        clean_names <- gsub("\\.", "_", clean_names) # "Hepatitis.B" => "Hepatitis_B"
        names(.) <- clean_names # Apply clean_names to dataframe column names
        . # return modified dataframe
    }

colnames(df_clean_column)
#  [1] "Country"                         "Year"                           
#  [3] "Status"                          "Life_expectancy"                
#  [5] "Adult_Mortality"                 "infant_deaths"                  
#  [7] "Alcohol"                         "percentage_expenditure"         
#  [9] "Hepatitis_B"                     "Measles"                        
# [11] "BMI"                             "under_five_deaths"              
# [13] "Polio"                           "Total_expenditure"              
# [15] "Diphtheria"                      "HIV_AIDS"                       
# [17] "GDP"                             "Population"                     
# [19] "thinness__1_19_years"            "thinness_5_9_years"             
# [21] "Income_composition_of_resources" "Schooling" 


##################
## Cleaner code ##
##################

df_life_expect <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/life_expectancy.csv") %>%
    filter(Year == 2015) %>%
    {
        clean_names <- make.names(names(.)) # "Hepatitis B" => "Hepatitis.B"
        clean_names <- gsub("\\.", "_", clean_names) # "Hepatitis.B" => "Hepatitis_B"
        names(.) <- clean_names
        . # return modified dataframe
    }

colnames(df_life_expect)
#  [1] "Country"                         "Year"                           
#  [3] "Status"                          "Life_expectancy"                
#  [5] "Adult_Mortality"                 "infant_deaths"                  
#  [7] "Alcohol"                         "percentage_expenditure"         
#  [9] "Hepatitis_B"                     "Measles"                        
# [11] "BMI"                             "under_five_deaths"              
# [13] "Polio"                           "Total_expenditure"              
# [15] "Diphtheria"                      "HIV_AIDS"                       
# [17] "GDP"                             "Population"                     
# [19] "thinness__1_19_years"            "thinness_5_9_years"             
# [21] "Income_composition_of_resources" "Schooling"   



#-----------------------------------------------------------------------------------------------------------#
#----------------------------------- Use gsub() with regular expression ------------------------------------#
#-----------------------------------------------------------------------------------------------------------#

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


########################
## Clean column names ##
########################

df_clean_column <- df_shopping %>%
    {
        clean_names <- gsub("[\\(\\)]", "", names(.))   # Remove parentheses
        clean_names <- gsub("\\$", "USD", clean_names) # Replace $ to USD
        clean_names <- gsub("\\s+|\\-", "_", clean_names)  # Replace one or more space characters or hyphen to one underscore "_"
        names(.) <- clean_names
        .
    }

head(df_clean_column)
#       Genre Age Annual_Income_kUSD Spending_Score_1_100
# 0001   Male  19                 15                   39
# 0002   Male  21                 15                   81
# 0003 Female  20                 16                    6
# 0004 Female  23                 16                   77
# 0005 Female  31                 17                   40
# 0006 Female  22                 17                   76