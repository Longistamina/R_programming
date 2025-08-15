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


#--------------------------------------------------------------------------------------------------#
#-------------------------------- Build Apriori model ---------------------------------------------#
#--------------------------------------------------------------------------------------------------#

##################################
## use apriori() to build model ##
##################################

rules <- apriori(
    data = item_list_basket,
    parameter = list(
        supp = 0.005,   # Only analyze items whose support >= 0.005
        conf = 0.1,     # Only analyze items whose confidence >= 0.1
        minlen = 2,     # At least 2 items in the rule (antecedent + consequent)
        maxlen = 10     # Maximum rule length
    )
)


#################################
## disply summary of the model ##
#################################

summary(rules)
# set of 19 rules

# rule length distribution (lhs + rhs):sizes
#  2 
# 19 

#    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#       2       2       2       2       2       2 

# summary of quality measures:
#     support           confidence        coverage            lift       
#  Min.   :0.005012   Min.   :0.1085   Min.   :0.03709   Min.   :0.6874  
#  1st Qu.:0.005814   1st Qu.:0.1234   1st Qu.:0.04210   1st Qu.:0.7815  
#  Median :0.007151   Median :0.1334   Median :0.05173   Median :0.8449  
#  Mean   :0.007872   Mean   :0.1319   Mean   :0.06083   Mean   :0.8487  
#  3rd Qu.:0.008588   3rd Qu.:0.1381   3rd Qu.:0.06867   3rd Qu.:0.8934  
#  Max.   :0.014837   Max.   :0.1578   Max.   :0.12210   Max.   :1.1161  
#      count      
#  Min.   : 75.0  
#  1st Qu.: 87.0  
#  Median :107.0  
#  Mean   :117.8  
#  3rd Qu.:128.5  
#  Max.   :222.0  

# mining info:
#              data ntransactions support confidence
#  item_list_basket         14963   0.005        0.1


################################################################
## display the association rules of the model using inspect() ##
################################################################

inspect(rules)
#      lhs                   rhs                support     confidence coverage  
# [1]  {pork}             => {whole milk}       0.005012364 0.1351351  0.03709149
# [2]  {domestic eggs}    => {whole milk}       0.005279690 0.1423423  0.03709149
# [3]  {newspapers}       => {whole milk}       0.005613847 0.1443299  0.03889594
# [4]  {frankfurter}      => {other vegetables} 0.005146027 0.1362832  0.03775981
# [5]  {frankfurter}      => {whole milk}       0.005279690 0.1398230  0.03775981
# [6]  {bottled beer}     => {whole milk}       0.007150972 0.1578171  0.04531177
# [7]  {canned beer}      => {whole milk}       0.006014837 0.1282051  0.04691573
# [8]  {shopping bags}    => {whole milk}       0.006348994 0.1334270  0.04758404
# [9]  {pip fruit}        => {whole milk}       0.006616320 0.1348774  0.04905433
# [10] {pastry}           => {whole milk}       0.006482657 0.1253230  0.05172759
# [11] {citrus fruit}     => {whole milk}       0.007150972 0.1345912  0.05313106
# [12] {bottled water}    => {whole milk}       0.007150972 0.1178414  0.06068302
# [13] {sausage}          => {whole milk}       0.008955423 0.1483942  0.06034886
# [14] {root vegetables}  => {whole milk}       0.007551962 0.1085495  0.06957161
# [15] {tropical fruit}   => {whole milk}       0.008220277 0.1213018  0.06776716
# [16] {yogurt}           => {whole milk}       0.011160863 0.1299611  0.08587850
# [17] {soda}             => {whole milk}       0.011628684 0.1197522  0.09710620
# [18] {rolls/buns}       => {whole milk}       0.013967787 0.1269745  0.11000468
# [19] {other vegetables} => {whole milk}       0.014836597 0.1215107  0.12210118

#      lift      count
# [1]  0.8557034  75  
# [2]  0.9013409  79  
# [3]  0.9139265  84  
# [4]  1.1161496  77  
# [5]  0.8853879  79  
# [6]  0.9993303 107  
# [7]  0.8118211  90  
# [8]  0.8448869  95  
# [9]  0.8540712  99  
# [10] 0.7935709  97  
# [11] 0.8522590 107  
# [12] 0.7461959 107  
# [13] 0.9396627 134  
# [14] 0.6873575 113  
# [15] 0.7681077 123  
# [16] 0.8229402 167  
# [17] 0.7582957 174  
# [18] 0.8040284 209  
# [19] 0.7694305 222  


inspect(sort(rules, by = "support", decreasing = TRUE)) # Display with decreasiong support order
#      lhs                   rhs                support     confidence coverage  
# [1]  {other vegetables} => {whole milk}       0.014836597 0.1215107  0.12210118
# [2]  {rolls/buns}       => {whole milk}       0.013967787 0.1269745  0.11000468
# [3]  {soda}             => {whole milk}       0.011628684 0.1197522  0.09710620
# [4]  {yogurt}           => {whole milk}       0.011160863 0.1299611  0.08587850
# [5]  {sausage}          => {whole milk}       0.008955423 0.1483942  0.06034886
# [6]  {tropical fruit}   => {whole milk}       0.008220277 0.1213018  0.06776716
# [7]  {root vegetables}  => {whole milk}       0.007551962 0.1085495  0.06957161
# [8]  {bottled beer}     => {whole milk}       0.007150972 0.1578171  0.04531177
# [9]  {citrus fruit}     => {whole milk}       0.007150972 0.1345912  0.05313106
# [10] {bottled water}    => {whole milk}       0.007150972 0.1178414  0.06068302
# [11] {pip fruit}        => {whole milk}       0.006616320 0.1348774  0.04905433
# [12] {pastry}           => {whole milk}       0.006482657 0.1253230  0.05172759
# [13] {shopping bags}    => {whole milk}       0.006348994 0.1334270  0.04758404
# [14] {canned beer}      => {whole milk}       0.006014837 0.1282051  0.04691573
# [15] {newspapers}       => {whole milk}       0.005613847 0.1443299  0.03889594
# [16] {domestic eggs}    => {whole milk}       0.005279690 0.1423423  0.03709149
# [17] {frankfurter}      => {whole milk}       0.005279690 0.1398230  0.03775981
# [18] {frankfurter}      => {other vegetables} 0.005146027 0.1362832  0.03775981
# [19] {pork}             => {whole milk}       0.005012364 0.1351351  0.03709149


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