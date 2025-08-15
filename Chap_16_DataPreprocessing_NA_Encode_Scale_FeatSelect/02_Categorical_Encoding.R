# Label encoder: is a step that converts categorical data into numerical ones for easier computing
# (Example: Yes - No => 1 - 0; GroupA - GroupB - GroupC => 0 - 1 - 2

options(width = 200) # To avoid wrapping head() and print()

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



#-----------------------------------------------------------------------------------------------------------------#
#------------------------------------------- Label Encoder -------------------------------------------------------#
#-----------------------------------------------------------------------------------------------------------------#

###################################
## Label Encoding with Tidyverse ##
###################################

df_encoded <-  df_baseball %>% 
    mutate(
        across(
            where(is.character) & !Name, # get all character-type (categorical) columns except "Name" column
            ~factor( # Apply label encoder
                x = .,
                levels = sort(unique(.)),
                labels = seq(from = 0, to = length(unique(.)) - 1, by = 1)
            )
        )
    )

str(df_encoded)
# tibble [1,015 × 7] (S3: tbl_df/tbl/data.frame)
#  $ Name       : chr [1:1015] "Adam_Donachie" "Paul_Bako" "Ramon_Hernandez" "Kevin_Millar" ...
#  $ Team       : Factor w/ 30 levels "0","1","2","3",..: 4 4 4 4 4 4 4 4 4 4 ...
#  $ Position   : Factor w/ 8 levels "0","1","2","3",..: 1 1 1 2 2 5 6 8 8 3 ...
#  $ Height     : num [1:1015] 74 74 72 72 73 69 69 71 76 71 ...
#  $ Weight     : num [1:1015] 180 215 210 210 188 176 209 200 231 180 ...
#  $ Age        : num [1:1015] 23 34.7 30.8 35.4 35.7 ...
#  $ PosCategory: Factor w/ 4 levels "0","1","2","3": 1 1 1 2 2 2 2 2 2 3 ...


#-------------------------------------------------------------------------------------------------------------------#
#------------------------------------------- One-hot Encoder -------------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------#

df_demo <- df_baseball %>% 
    select(Name, Team, PosCategory) %>% # Pick out columns Name and PosCategory for demo
    filter(Name != "Chris_Young", Name != "Tony_Pe?a") %>% # Remove non-unique name
    {column_to_rownames(., var = "Name")} %>% # Change Name column to rownames (like index)
    mutate(
        across(
            everything(), # apply to all columns (Team, PosCategory)
            ~as.factor(.) # Convert to factor-type
        )
    )

head(df_demo)
#                 Team PosCategory
# Adam_Donachie    BAL     Catcher
# Paul_Bako        BAL     Catcher
# Ramon_Hernandez  BAL     Catcher
# Kevin_Millar     BAL   Infielder
# Chris_Gomez      BAL   Infielder
# Brian_Roberts    BAL   Infielder


############################################################
## One-hot Encoding with dummyVars() from "caret" package ##
############################################################

# conda install -c conda-forge r-caret
# install.packages("caret")

library(caret)

#------------------------------
## Perform on specific categorical variables/columns
#------------------------------

# Create a dummy (one-hot encoder) object with below information
dummy <- dummyVars( 
    formula = " ~ `PosCategory`", # This means performing one-hot encoding on only `PosCategory` variable
    data = df_demo, # input data
    sep = "_" # Only work if the categorical columns are factor-type, not character
)

# Create encoded data from original data and dummy object
df_onehot <- data.frame( 
    predict(
        object = dummy,
        newdata = df_demo # input data
    )
)

head(df_onehot) # Only the one-hot encoded part
#                 PosCategory_Catcher PosCategory_Infielder PosCategory_Outfielder PosCategory_Pitcher
# Adam_Donachie                     1                     0                      0                   0
# Paul_Bako                         1                     0                      0                   0
# Ramon_Hernandez                   1                     0                      0                   0
# Kevin_Millar                      0                     1                      0                   0
# Chris_Gomez                       0                     1                      0                   0
# Brian_Roberts                     0                     1                      0                   0


# Column-Bind the df_onehot to the original df_demo to form final encoded data
df_encoded_final <- df_demo %>% 
    select(-`PosCategory`) %>%
    {cbind(., df_onehot)}

head(df_encoded_final)
#                 Team PosCategory_Catcher PosCategory_Infielder PosCategory_Outfielder PosCategory_Pitcher
# Adam_Donachie    BAL                   1                     0                      0                   0
# Paul_Bako        BAL                   1                     0                      0                   0
# Ramon_Hernandez  BAL                   1                     0                      0                   0
# Kevin_Millar     BAL                   0                     1                      0                   0
# Chris_Gomez      BAL                   0                     1                      0                   0
# Brian_Roberts    BAL                   0                     1                      0                   0
    


#--------------------------------------
## Perform on all categorical variables/column
#--------------------------------------

# Create a dummy (one-hot encoder) object with below information
dummy <- dummyVars( 
    formula = " ~ .", # This means performing one-hot encoding on all given factor/character variables (the ".")
    data = df_demo, # input data
    sep = "_" # Only work if the categorical columns are factor-type, not character
)

# Create encoded data from original data and dummy object
df_encoded_final <- data.frame( 
    predict(
        object = dummy,
        newdata = df_demo # input data
    )
)

## NOTE: Do not need to cbind() anymore since all categorical columns have been one-hot encoded

str(df_encoded_final)
# 'data.frame':   1011 obs. of  34 variables:
#  $ Team_ANA              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_ARZ              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_ATL              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_BAL              : num  1 1 1 1 1 1 1 1 1 1 ...
#  $ Team_BOS              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_CHC              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_CIN              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_CLE              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_COL              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_CWS              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_DET              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_FLA              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_HOU              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_KC               : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_LA               : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_MIN              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_MLW              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_NYM              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_NYY              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_OAK              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_PHI              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_PIT              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_SD               : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_SEA              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_SF               : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_STL              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_TB               : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_TEX              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_TOR              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ Team_WAS              : num  0 0 0 0 0 0 0 0 0 0 ...
#  $ PosCategory_Catcher   : num  1 1 1 0 0 0 0 0 0 0 ...
#  $ PosCategory_Infielder : num  0 0 0 1 1 1 1 1 1 0 ...
#  $ PosCategory_Outfielder: num  0 0 0 0 0 0 0 0 0 1 ...
#  $ PosCategory_Pitcher   : num  0 0 0 0 0 0 0 0 0 0 ...

    