# conda install -c conda-forge r-arules r-devtools
# install.packages(c("arules", "devtools"))

library("arules")
library("devtools")


#----------------------------------------------------------------------------------------------------#
#-------------------------------- Read transaction data ---------------------------------------------#
#----------------------------------------------------------------------------------------------------#

##########################################################
## Read the transactions or item lists in BASKET format ##
##########################################################

# Use read.transactions() to read transaction data (often a .csv file)
item_list_basket = read.transactions(
    file = "Chap_23_UnsupLearn_AssociationRules_Apriori/data_chap_23/ItemList.csv",
    format = "basket", # Use basket format, ONE ROW ~ ONE TRANSACTION ~ MANY ITEMS
    sep = ",",
    cols = 1, # Specify the comlumn index or column name containing the transaction ID
    skip = 1 # Skip the first header row
)


# Print out the structure of the item_list object
print(item_list_basket)
# transactions in sparse format with
#  14963 transactions (rows) and
#  167 items (columns)


# Print out some first lines of the item_list (use head() to access the first ones, then inspect() to display them)
inspect(head(item_list_basket))
#     items                                              transactionID
# [1] {sausage, semi-finished bread, whole milk, yogurt} 1            
# [2] {pastry, salty snack, whole milk}                  2            
# [3] {canned beer, misc. beverages}                     3            
# [4] {hygiene articles, sausage}                        4            
# [5] {pickled vegetables, soda}                         5            
# [6] {curd, frankfurter}                                6 


# Print out all the content (not use head())
inspect(item_list_basket)


# Print out all the item names (item labels) within the item_list (ensure that the items were properly separated)
itemLabels(item_list_basket)
#   [1] "abrasive cleaner"          "artif. sweetener"         
#   [3] "baby cosmetics"            "bags"                     
# ....................................................      
# [165] "whole milk"                "yogurt"                   
# [167] "zwieback"       


##########################################################
## Read the transactions or item lists in SINGLE format ##
##########################################################

# Use read.transactions() to read transaction data (often a .csv file)
item_list_single = read.transactions(
    file = "Chap_23_UnsupLearn_AssociationRules_Apriori/data_chap_23/ItemList.csv",
    format = "single", # Use single format, ONE ROW ~ ONE TRANSACTION ~ ONE ITEM
    sep = ",",
    cols = c(1,2), # Specify the comlumn indices or names containing the transaction ID and Item respectively
    skip = 1 # Skip the first header row
)


# Print out the structure of the item_list object
print(item_list_single)
# transactions in sparse format with
#  14963 transactions (rows) and
#  165 items (columns)


# Print out some first lines of the item_list (use head() to access the first ones, then inspect() to display them)
inspect(head(item_list_single))
#                       items transactionID
# [1]               {sausage}             1
# [2]           {frankfurter}            10
# [3] {fruit/vegetable juice}           100
# [4]            {photo/film}          1000
# [5]            {newspapers}         10000
# [6]            {whole milk}         10001


# Print out all the content (not use head())
inspect(item_list_single)


# Print out all the item names (item labels) within the item_list (ensure that the items were properly separated)
itemLabels(item_list_single)
#   [1] "abrasive cleaner"          "artif. sweetener"         
#   [3] "baby cosmetics"            "bags"                     
# ....................................................      
# [163] "whole milk"                "yogurt"                   
# [165] "zwieback"     


########################
## Compare two format ##
########################

# Get the item labels for both lists
labels_basket <- itemLabels(item_list_basket)
labels_single <- itemLabels(item_list_single)


# Find items in item_list_basket but not in item_list_single
diff_basket_not_single <- setdiff(labels_basket, labels_single)
print("Items in item_list_basket but not in item_list_single:")
print(diff_basket_not_single)
# [1] "Items in item_list_basket but not in item_list_single:"
# [1]     "cream cheese"    "roll products"   "rubbing alcohol" "toilet cleaner" 


# Find items in item_list_single but not in item_list_basket
diff_single_not_basket <- setdiff(labels_single, labels_basket)
print("Items in item_list_single but not in item_list_basket:")
print(diff_single_not_basket)
# [1] "Items in item_list_single but not in item_list_basket:"
# [1]      "cream cheese "  "roll products "


## The differences shown here are due to the trailing space characters => must check carefully ##


#------------------------------------------------------------------------------------------------#
#-------------------------------- Build Eclat model ---------------------------------------------#
#------------------------------------------------------------------------------------------------#

################################
## use eclat() to build model ##
################################

frequent_items <- eclat(
    data = item_list_basket,
    parameter = list(
        supp = 0.01,    # Only analyze items whose support >= 0.01
        minlen = 2,     # At least 2 items in the rule (antecedent + consequent)
        maxlen = 10     # Maximum rule length
    )
)


#################################
## disply summary of the model ##
#################################

summary(frequent_items)
# set of 5 itemsets

# most frequent items:
#       whole milk other vegetables       rolls/buns             soda 
#                4                2                2                1 
#           yogurt          (Other) 
#                1                0 

# element (itemset/transaction) length distribution:sizes
# 2 
# 5 

#    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#       2       2       2       2       2       2 

# summary of quality measures:
#     support            count    
#  Min.   :0.01056   Min.   :158  
#  1st Qu.:0.01116   1st Qu.:167  
#  Median :0.01163   Median :174  
#  Mean   :0.01243   Mean   :186  
#  3rd Qu.:0.01397   3rd Qu.:209  
#  Max.   :0.01484   Max.   :222  

# includes transaction ID lists: FALSE 

# mining info:
#              data ntransactions support
#  item_list_basket         14963    0.01


################################################################
## display the association rules of the model using inspect() ##
################################################################

inspect(frequent_items)
#     items                          support    count
# [1] {whole milk, yogurt}           0.01116086 167  
# [2] {soda, whole milk}             0.01162868 174  
# [3] {rolls/buns, whole milk}       0.01396779 209  
# [4] {other vegetables, rolls/buns} 0.01055938 158  
# [5] {other vegetables, whole milk} 0.01483660 222  


inspect(sort(frequent_items, by = "support", decreasing = TRUE)) # Display with decreasiong support order
#     items                          support    count
# [1] {other vegetables, whole milk} 0.01483660 222  
# [2] {rolls/buns, whole milk}       0.01396779 209  
# [3] {soda, whole milk}             0.01162868 174  
# [4] {whole milk, yogurt}           0.01116086 167  
# [5] {other vegetables, rolls/buns} 0.01055938 158 


#############################
## Plot the item frequency ##
#############################
library(RColorBrewer)

arules:::itemFrequencyPlot( # Draw a barplot show the relative frequency of each item
    x = item_list_basket,
    topN = 10, # Draw top 10 items only
    main = "Relative Item Frequency Plot",
    type = "relative",
    ylab = "Item Frequency (relative)",
    col = brewer.pal(10, "Dark2")
)