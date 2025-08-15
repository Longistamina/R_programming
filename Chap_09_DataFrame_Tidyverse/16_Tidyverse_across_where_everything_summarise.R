options(width = 200) # expand the display width of terminal

# across() helps to apply functions to multiple columns
# where() helps to select columns based on a condition
# everything() selects all columns without any condition

# Can combine those with summarise() to summarize data across multiple columns


# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("Chap_09_DataFrame_Tidyverse/data_chap_09/pokemon.csv") %>%
    select(-`#`) %>% # Remove the `#` column
    {column_to_rownames(., var = "Name")} # Set the column "Name" as rownames (like index)

head(df_pokemon, n = 5)
#                       Type 1 Type 2 Total HP Attack Defense Sp. Atk Sp. Def Speed Generation Legendary
# Bulbasaur              Grass Poison   318 45     49      49      65      65    45          1     FALSE
# Ivysaur                Grass Poison   405 60     62      63      80      80    60          1     FALSE
# Venusaur               Grass Poison   525 80     82      83     100     100    80          1     FALSE
# VenusaurMega Venusaur  Grass Poison   625 80    100     123     122     120    80          1     FALSE
# Charmander              Fire   <NA>   309 39     52      43      60      50    65          1     FALSE

str(df_pokemon)
#  $ Type 1    : chr  "Grass" "Grass" "Grass" "Grass" ...
#  $ Type 2    : chr  "Poison" "Poison" "Poison" "Poison" ...
#  $ Total     : num  318 405 525 625 309 405 534 634 634 314 ...
#  $ HP        : num  45 60 80 80 39 58 78 78 78 44 ...
#  $ Attack    : num  49 62 82 100 52 64 84 130 104 48 ...
#  $ Defense   : num  49 63 83 123 43 58 78 111 78 65 ...
#  $ Sp. Atk   : num  65 80 100 122 60 80 109 130 159 50 ...
#  $ Sp. Def   : num  65 80 100 120 50 65 85 85 115 64 ...
#  $ Speed     : num  45 60 80 80 65 80 100 100 100 43 ...
#  $ Generation: num  1 1 1 1 1 1 1 1 1 1 ...
#  $ Legendary : logi  FALSE FALSE FALSE FALSE FALSE FALSE ...


#------------------------------------------------------------------------------------------------------------#
#--------------------------------------- across() - everything() --------------------------------------------#
#------------------------------------------------------------------------------------------------------------#

# Combine across() with everything() to apply a function to all columns without any filtering condition
# Can also combine with summarise() to summarize data across multiple columns


##################################################################################################
## Apply summarise() - across() - everything() - class() to check the data types of each column ##
##################################################################################################

df_column_type <- df_pokemon %>%
    summarise(
        across(
            everything(), # Apply to all columns
            ~class(.) # Check for the data type of applied columns
        )
    )

print(df_column_type)
#      Type 1    Type 2   Total      HP  Attack Defense Sp. Atk Sp. Def   Speed Generation Legendary
# 1 character character numeric numeric numeric numeric numeric numeric numeric    numeric   logical 


#####################################################################################################
## Apply summarise() - across() - everything() - sum(is.na()) to check the the number of NA values ##
#####################################################################################################

df_NA_check <- df_pokemon %>%
    summarise(
        across(
            everything(), # Apply to all columns
            ~sum(is.na(.)) # Each NA position will be counted as 1 or TRUE => use sum() to get the total number of NAs
        )
    )

print(df_NA_check)
#   Type 1 Type 2 Total HP Attack Defense Sp. Atk Sp. Def Speed Generation Legendary
# 1      0    386     0  0      0       0       0       0     0          0         0


#-------------------------------------------------------------------------------------------------------------------#
#------------------------------------------ across() - where() -----------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------#

# Combine across() with where() to apply a function to columns satisfied conditions only

# - `where(is.numeric)` - selects numeric columns
# - `where(is.character)` - selects character columns  
# - `where(is.factor)` - selects factor columns

# & - and
# | - or
# ! = not


############################################################################################################
## Apply mutate() - across() - where() - log() to transform all quantitative/numeric columns to log scale ##
############################################################################################################

df_log_scale <- df_pokemon %>%
    mutate(
        across(
            where(is.numeric) & !`Generation`, # filter for numeric/quantitative column, but ignore Generation since it's categorical
            ~log(.) # apply logarith transformation (scaling) for all numeric column
        )
    )

str(df_log_scale)
#  $ Type 1    : chr  "Grass" "Grass" "Grass" "Grass" ...
#  $ Type 2    : chr  "Poison" "Poison" "Poison" "Poison" ...
#  $ Total     : num  5.76 6 6.26 6.44 5.73 ...
#  $ HP        : num  3.81 4.09 4.38 4.38 3.66 ...
#  $ Attack    : num  3.89 4.13 4.41 4.61 3.95 ...
#  $ Defense   : num  3.89 4.14 4.42 4.81 3.76 ...
#  $ Sp. Atk   : num  4.17 4.38 4.61 4.8 4.09 ...
#  $ Sp. Def   : num  4.17 4.38 4.61 4.79 3.91 ...
#  $ Speed     : num  3.81 4.09 4.38 4.38 4.17 ...
#  $ Generation: num  1 1 1 1 1 1 1 1 1 1 ...
#  $ Legendary : logi  FALSE FALSE FALSE FALSE FALSE FALSE ...


#####################################################################################################
## Apply mutate() - across() - where() - as.factor() to convert categorical columns to factor-type ##
#####################################################################################################

df_factor_convert <- df_pokemon %>%
    mutate(
        across(
            where(is.character) | `Generation` | `Legendary`, # Apply to all character columns, but also include Generation and Legendary (they are categorical too)
            ~as.factor(.)
        )
    )

str(df_factor_convert)
#  $ Type 1    : Factor w/ 18 levels "Bug","Dark","Dragon",..: 10 10 10 10 7 7 7 7 7 18 ...
#  $ Type 2    : Factor w/ 18 levels "Bug","Dark","Dragon",..: 14 14 14 14 NA NA 8 3 8 NA ...
#  $ Total     : num  318 405 525 625 309 405 534 634 634 314 ...
#  $ HP        : num  45 60 80 80 39 58 78 78 78 44 ...
#  $ Attack    : num  49 62 82 100 52 64 84 130 104 48 ...
#  $ Defense   : num  49 63 83 123 43 58 78 111 78 65 ...
#  $ Sp. Atk   : num  65 80 100 122 60 80 109 130 159 50 ...
#  $ Sp. Def   : num  65 80 100 120 50 65 85 85 115 64 ...
#  $ Speed     : num  45 60 80 80 65 80 100 100 100 43 ...
#  $ Generation: Factor w/ 6 levels "1","2","3","4",..: 1 1 1 1 1 1 1 1 1 1 ...
#  $ Legendary : Factor w/ 2 levels "FALSE","TRUE": 1 1 1 1 1 1 1 1 1 1 ...


################################################################################################
## Apply summarise() - across() - where() - mean() to calculate mean for quantitative columns ##
################################################################################################

df_mean_quantitative <- df_pokemon %>%
    summarise(
        across(
            where(is.numeric) & !`Generation`,
            ~mean(.)
        )
    )

print(df_mean_quantitative)
#      Total       HP   Attack Defense Sp. Atk Sp. Def   Speed
# 1 435.1025 69.25875 79.00125 73.8425   72.82 71.9025 68.2775


#-------------------------------------------------------------------------------------------------------------------#
#---------------------------------------- apply custom function {} -------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------#

####################################################################################################
## Apply reframe() - across() - where() - custom function {} to calculate min, Q1, Q2, Q3 and max ##
####################################################################################################

df_percentile <- df_pokemon %>%
    reframe(
        across(
            where(is.numeric) & !`Generation`,
            ~{
                x <- . # Assign the satisfied column represented by "." to "x"
                percentile_x <- quantile(x, probs = seq(0, 1, 0.25), na.rm = FALSE, names = FALSE) # This will be the output
                # seq(0, 1, 0.25) = c(0, 0.25, 0.5, 0.75, 1) => to calculate min, Q1, Q2, Q3 and max
           }
        )
    ) %>%
    {
        rownames(.) <- c("Min", "Q1", "Q2", "Q3", "Max") # assign row names
        . # Return the modified dataframe
    } 

print(df_percentile)
#     Total  HP Attack Defense Sp. Atk Sp. Def Speed
# Min   180   1      5       5   10.00      20     5
# Q1    330  50     55      50   49.75      50    45
# Q2    450  65     75      70   65.00      70    65
# Q3    515  80    100      90   95.00      90    90
# Max   780 255    190     230  194.00     230   180