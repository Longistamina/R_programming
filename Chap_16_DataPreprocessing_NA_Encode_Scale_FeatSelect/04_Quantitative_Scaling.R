# Scaling is a step that brings the quantitative variables "closer"
# It reduces the gap created by unit (like age 0~100 but salary 1000~10000)

#################
## Import data ##
#################

library(tidyverse)

df_baseball <- read_csv(
    file = "Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/baseball.csv"
    # col_select = !c("Name") # to exclude the Name column if needed
)

str(df_baseball)
# spc_tbl_ [1,015 × 7] (S3: spec_tbl_df/tbl_df/tbl/data.frame)
#  $ Name       : chr [1:1015] "Adam_Donachie" "Paul_Bako" "Ramon_Hernandez" "Kevin_Millar" ...
#  $ Team       : chr [1:1015] "BAL" "BAL" "BAL" "BAL" ...
#  $ Position   : chr [1:1015] "Catcher" "Catcher" "Catcher" "First_Baseman" ...
#  $ Height     : num [1:1015] 74 74 72 72 73 69 69 71 76 71 ...
#  $ Weight     : num [1:1015] 180 215 210 210 188 176 209 200 231 180 ...
#  $ Age        : num [1:1015] 23 34.7 30.8 35.4 35.7 ...
#  $ PosCategory: chr [1:1015] "Catcher" "Catcher" "Catcher" "Infielder" ...



#---------------------------------------------------------------------------------------------------------------#
#------------------------------------------- Log Scaling -------------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# Should use this when the data is right skewed

df_log_scaled <- df_baseball %>%
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~ifelse(. != 0, logb(.), logb(. + 0.005)) # Applied logarith base e (natural logarith) scaling
        )
    )

str(df_log_scaled)
#  $ Height     : num [1:1015] 4.3 4.3 4.28 4.28 4.29 ...
#  $ Weight     : num [1:1015] 5.19 5.37 5.35 5.35 5.24 ...
#  $ Age        : num [1:1015] 3.14 3.55 3.43 3.57 3.58 ...


#---------------------------------------------------------------------------------------------------------------#
#----------------------------------------- Standard Scaling ----------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# Only apply this if the quantitative variables are normally distributed
# Use shapiro test to check for normality

df_standard_scaled <- df_baseball %>%
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~as.numeric(scale(., center = TRUE, scale = TRUE)) # Applied standard scaling
        )
    )

str(df_standard_scaled)
#  $ Height     : num [1:1015] 0.134 0.134 -0.73 -0.73 -0.298 ...
#  $ Weight     : num [1:1015] -1.025 0.656 0.415 0.415 -0.641 ...
#  $ Age        : num [1:1015] -1.33 1.39 0.48 1.56 1.62 ...


#-------------------------------------------------------------------------------------------------------------#
#----------------------------------------- MinMax Scaling ----------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

# Use this when the data is not normally distributed but don't have outliers
# Use boxplot to check for outliers

# After scaling, the value will range from 0-1

df_minmax_scaled <- df_baseball %>%
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~{ # # Applied min-max scaling
                x <- .
                (x - range(x)[1]) / (range(x)[2] - range(x)[1]) # range(x)[1] is min and range(x)[2] is max
            } 
        )
    )

str(df_minmax_scaled)
#  $ Height     : num [1:1015] 0.438 0.438 0.312 0.312 0.375 ...
#  $ Weight     : num [1:1015] 0.214 0.464 0.429 0.429 0.271 ...
#  $ Age        : num [1:1015] 0.0757 0.4993 0.3577 0.5261 0.5362 ...


#-------------------------------------------------------------------------------------------------------------#
#----------------------------------------- Robust Scaling ----------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

# Use this when the data is not normally distributed but don't have outliers
# Use boxplot to check for outliers

df_robust_scaled <- df_baseball %>%
    mutate(
        across(
            where(is.numeric), # applied to quantitative data only
            ~{ # # Applied robust scaling
                x <- .
                (x - median(x)) / IQR(x) # range(x)[1] is min and range(x)[2] is max
            } 
        )
    )

str(df_robust_scaled)
#  $ Height     : num [1:1015] 0 0 -0.667 -0.667 -0.333 ...
#  $ Weight     : num [1:1015] -0.69 0.517 0.345 0.345 -0.414 ...
#  $ Age        : num [1:1015] -0.849 1.174 0.498 1.302 1.35 ...