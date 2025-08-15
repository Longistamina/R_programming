library(tidyverse)

df_baseball = read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/baseball.csv")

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
#------------------------------------------- Train - Test Split ------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# Train-test split is a fundamental technique in machine learning that addresses a critical question: 
# "how well will your model perform on data it has never seen before?" 

# The primary purpose is to evaluate a model's ability to generalize to new, unseen data 
# rather than simply memorizing the training examples


#########################
## Get train_row_index ##
#########################

set.seed(42) # Set seed for reproducible random sampling
train_row_index <- sample(1:nrow(df_baseball), 0.8*nrow(df_baseball)) # 70-80% random observations go to train test


####################
## Get train_data ##
####################
train_data <- df_baseball[train_row_index, ] # Query and get the train_data using train_row_index

nrow(train_data) # 812 (= 80% of 1015 rows from original df_baseball)


###################
## Get test_data ##
###################
test_data <- df_baseball[-train_row_index, ] # Query and get the test_data (remaining) using -train_row_index ("-" means NOT)

nrow(test_data) # 203 (= 20% of 1015 rows from original df_baseball)