# tidyverse joins are like pd.merge() in python

# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

# inner_join()
# left_join()
# right_join()
# full_join()
# multi-columns join
# semi_join()
# anti_join()
# nest_join()

######################
## create demo data ##
######################

## Customer data
customers <- tibble(
  customer_id = c(1, 2, 3, 4),
  name = c("Alice", "Bob", "Charlie", "Diana"),
  city = c("New York", "Boston", "Chicago", "Miami")
)
print(customers)
#   customer_id name    city    
# 1           1 Alice   New York
# 2           2 Bob     Boston  
# 3           3 Charlie Chicago 
# 4           4 Diana   Miami  


## Orders data
orders <- tibble(
  order_id = c(101, 102, 103),
  cust_id = c(1, 2, 1),
  amount = c(250, 180, 320),
  city = c("NYC", "BOS", "NYC")
)
print(orders)
#   order_id cust_id amount city 
# 1      101       1    250 NYC  
# 2      102       2    180 BOS  
# 3      103       1    320 NYC  


#---------------------------------------#
#----------- inner_join() --------------#
#---------------------------------------#

# inner_join(x, y) only keeps observations from x that have a matching key in y

# Inner join - only customers who have orders
result_inner <- customers %>%
  inner_join(orders, by = c("customer_id" = "cust_id"))

print(result_inner)
#   customer_id name  city.x   order_id amount city.y
#         <dbl> <chr> <chr>       <dbl>  <dbl> <chr> 
# 1           1 Alice New York      101    250 NYC   
# 2           1 Alice New York      103    320 NYC   
# 3           2 Bob   Boston        102    180 BOS   


#--------------------------------------#
#----------- left_join() --------------#
#--------------------------------------#

# left_join(x, y) keeps all observations in x

# Left join with suffix parameter for duplicate columns
result_left_with_suffix <- customers %>%
  left_join(orders, by = c("customer_id" = "cust_id"), 
            suffix = c("_customer", "_order"))

print(result_left_with_suffix)
#   customer_id name    city_customer order_id amount city_order
#         <dbl> <chr>   <chr>            <dbl>  <dbl> <chr>     
# 1           1 Alice   New York           101    250 NYC       
# 2           1 Alice   New York           103    320 NYC       
# 3           2 Bob     Boston             102    180 BOS       
# 4           3 Charlie Chicago             NA     NA NA        
# 5           4 Diana   Miami               NA     NA NA        


#----------------------------------------#
#----------- rightt_join() --------------#
#----------------------------------------#

# rightt_join(x, y) keeps all observations in y

# Right join with suffix parameter for duplicate columns
result_right_with_suffix <- customers %>%
  right_join(orders, by = c("customer_id" = "cust_id"),
             suffix = c("_customer", "_order"))

print(result_right_with_suffix)
#   customer_id name  city_customer order_id amount city_order
#         <dbl> <chr> <chr>            <dbl>  <dbl> <chr>     
# 1           1 Alice New York           101    250 NYC       
# 2           1 Alice New York           103    320 NYC       
# 3           2 Bob   Boston             102    180 BOS    


#--------------------------------------#
#----------- full_join() --------------#
#--------------------------------------#

# full_join(x, y) keeps all observations in x and y

# Full join - all customers and all orders
# add suffix parameter for duplicate columns
result_full <- customers %>%
  full_join(orders, by = c("customer_id" = "cust_id"),
            suffix = c("_customer", "_order"))

print(result_full)
#   customer_id name    city_customer order_id amount city_order
#         <dbl> <chr>   <chr>            <dbl>  <dbl> <chr>     
# 1           1 Alice   New York           101    250 NYC       
# 2           1 Alice   New York           103    320 NYC       
# 3           2 Bob     Boston             102    180 BOS       
# 4           3 Charlie Chicago             NA     NA NA        
# 5           4 Diana   Miami               NA     NA NA   


#-----------------------------------------#
#--------- multi-column joins ------------#
#-----------------------------------------#

###################################################
## Join on multiple columns with different names ##
###################################################

sales <- tibble(
  company_code = c("A", "A", "B", "B"),
  region_id = c(1, 2, 1, 2),
  revenue = c(1000, 1500, 800, 1200)
)

targets <- tibble(
  comp_id = c("A", "A", "B", "C"),
  reg_num = c(1, 2, 1, 1),
  target = c(900, 1400, 750, 1000)
)

multi_join <- sales %>%
  left_join(targets, 
            by = c("company_code" = "comp_id", "region_id" = "reg_num"))
            # Join on multiple columns with different names

print(multi_join)
#   company_code region_id revenue target
# 1 A                    1    1000    900
# 2 A                    2    1500   1400
# 3 B                    1     800    750
# 4 B                    2    1200     NA


#############################################
## Join on multiple identical column names ##
#############################################

sales_same_names <- tibble(
  company = c("A", "A", "B"),
  region = c(1, 2, 1),
  revenue = c(1000, 1500, 800)
)

targets_same_names <- tibble(
  company = c("A", "B", "C"),
  region = c(1, 1, 1),
  target = c(900, 750, 1000)
)

identical_join <- sales_same_names %>%
  left_join(targets_same_names, by = c("company", "region"))
  # Join on multiple identical column names

print(identical_join)
#   company region revenue target
# 1 A            1    1000    900
# 2 A            2    1500     NA
# 3 B            1     800    750


#-------------------------------------------#
#------------- semi_join() -----------------#
#-------------------------------------------#

# semi_join(x, y) return all rows from x with a match in y
# (meaning the output only shows the information of x)

# Semi join - customers who have placed orders (no order details added)
customers_with_orders <- customers %>%
  semi_join(orders, by = c("customer_id" = "cust_id"))

print(customers_with_orders) # show no information about others
#   customer_id name  city    
# 1           1 Alice New York
# 2           2 Bob   Boston 


#-------------------------------------------#
#------------- anti_join() -----------------#
#-------------------------------------------#

# anti_join(x, y) return all rows from x without a match in y
# (meaning the output only shows the information of x)

# Anti join - customers who haven't placed orders
customers_without_orders <- customers %>%
  anti_join(orders, by = c("customer_id" = "cust_id"))

print(customers_without_orders) # show no information about others
#   customer_id name    city   
# 1           3 Charlie Chicago
# 2           4 Diana   Miami 


#-------------------------------------------#
#------------- nest_join() -----------------#
#-------------------------------------------#

# nest_join(x, y) leaves x almost unchanged, except that it adds a new list-column, 
# where each element contains the rows from y that match the corresponding row in x

# Nest join - customers with nested order data
nested_result <- customers %>%
  nest_join(orders, by = c("customer_id" = "cust_id"), name = "orders_data")

print(nested_result)
#   customer_id name    city     orders_data     
# 1           1 Alice   New York <tibble [2 × 3]>
# 2           2 Bob     Boston   <tibble [1 × 3]>
# 3           3 Charlie Chicago  <tibble [0 × 3]>
# 4           4 Diana   Miami    <tibble [0 × 3]>

# It creates a new columns named "orders_data" defined by "name = ..." parameter
# This column stores a list of y indices where y matches x