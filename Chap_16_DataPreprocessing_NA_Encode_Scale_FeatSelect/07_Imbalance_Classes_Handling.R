# Dataset Imbalance: assume we have a dataset with 4 output labels A, B, C and D. 
# 		   But 85% of the data output is A,
# 		   while B, C and D each occupy 5%
# 		   => Imbalanced ouput classes/labels
# 		   => Encounter Accuracy Paradox: the accuracy of model is very high, but only for one specific label, the for others is low

# Check the imbalance in each specific feature, not all along the dataset

# One of the best way to check for the imbalance is using BAR CHART

# Assume a feature have 2 classes / labels:
# 	+Balance feature: 50/50 ~ 40/60
# 	+Imbalance feature: 70/30 ~ 80/20

library(tidyverse)

df_admit <- read_csv("Chap_16_DataPreprocessing_NA_Encode_Scale_FeatSelect/data_chap_16/binary.csv")
head(df_admit)
#   admit   gre   gpa  rank
# 1     0   380  3.61     3
# 2     1   660  3.67     3
# 3     1   800  4        1
# 4     1   640  3.19     4
# 5     0   520  2.93     4
# 6     1   760  3        2

table(df_admit$admit)
#   0   1 
# 273 127 

## As we can see, there is an imbalance between classs 0 and 1 => Affect the accuracy of model

# Below are some methods to handle imbalanced dataset

#---------------------------------------------------------------------------------------------------------#
#---------------------------------------- Collect more data ----------------------------------------------#
#---------------------------------------------------------------------------------------------------------#

# This is the best method to solve imbalanced dataset, also the most effective way

# But it is rarely preferred since it will cost more time and money to collect more data


#---------------------------------------------------------------------------------------------------------#
#------------------------------------ UnderSample - DownSample -------------------------------------------#
#---------------------------------------------------------------------------------------------------------#

# Under-sampling (or Down-sampling): eliminate some observations of major classes to achieve class balance

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

set.seed(42) # Set seed for reproducible
df_admit_down <- downSample(
    x = df_admit[, -1],             # All columns except 'admit'
    y = as.factor(df_admit$admit),  # The target variable as a factor
    yname = "admit"
)

table(df_admit_down$admit)
#   0   1 
# 127 127 


#---------------------------------------------------------------------------------------------------------#
#------------------------------------- OverSample - UpSample ---------------------------------------------#
#---------------------------------------------------------------------------------------------------------#

# Over-sampling (or Up-sampling): duplicate some observations of the minor classes to achieve balance
# => produce overlapped observations

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

set.seed(42) # Set seed for reproducible
df_admit_up <- upSample(
    x = df_admit[, -1],             # All columns except 'admit'
    y = as.factor(df_admit$admit),  # The target variable as a factor
    yname = "admit"
)

table(df_admit_up$admit)
#   0   1 
# 273 273 


#---------------------------------------------------------------------------------------------------------#
#---------------------------------------- ADAS - OverSample ----------------------------------------------#
#---------------------------------------------------------------------------------------------------------#

# ADAS (Adaptive Synthetic Sampling) 
# it uses ADASYN algorithm to create K data points near original ones (no overlaps)

# ADAS is a member of SMOTE algorithm family
# SMOTE stands for Synthetic Minority Over-sampling Technique

# conda install -c conda-forge r-smotefamily
# install.packages("smotefamily")

library(smotefamily)

adas_result <- ADAS(
    X = df_admit[, -1],                  # All columns except 'admit'
    target = as.factor(df_admit$admit),  # The target variable as a factor
    K = 5 # Use 5 nearest neighbors to generate new simulated observation
) # => Return an ADAS object, not the modified data

df_admit_adas <- adas_result$data # Extract data from the smote_result object

str(df_admit_adas)
#  $ gre  : num [1:527] 300 600 460 700 800 520 660 480 560 660 ...
#  $ gpa  : num [1:527] 2.84 3.15 3.64 3.56 3.22 3.3 3.14 2.62 3.48 4 ...
#  $ rank : num [1:527] 2 2 1 2 1 2 2 2 2 2 ...
#  $ class: chr [1:527] "1" "1" "1" "1" ...

## NOTE: after running smote, the output variable name becomes "class" automatically ##

rename(df_admit_adas, admit = class) # Change the output variable name back to "admit"

table(df_admit_adas$class)
#   0   1 
# 273 265 