# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv")
head(df_pokemon)


#--------------------------------------------------------------#
#-------- use pull() to extract a column as a vector ----------#
#--------------------------------------------------------------#

# pull() is similar to $. It's mostly useful because it looks a little nicer in pipes, 
# it also works with remote data frames, and it can optionally name the output.


###################################
## Pull using var = column_index ##
###################################

## Pull out last column ##
legendary <- df_pokemon %>%
    pull(var = -1) # The index of the column to be pulled out (-1 here is the last column Legendary)

print(legendary)
# [1] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE


## Pull out sp_defense column ##
sp_defense <- df_pokemon %>%
    pull(var = 10) # The index of `Sp. Def` column

print(sp_defense)
# [1]  65  80 100 120  50  65  85  85 115  64  80 105 115  20  25  80  20  25
# [19]  80  80  35  50  70  80  35  70  31  61  54  79  50  80  30  55  40  55


##################################
## Pull using var = column_name ##
##################################

## Pull out Name column ##
pokemon_name <- df_pokemon %>%
    pull(var = Name)

print(pokemon_name)
# [1] "Bulbasaur"                 "Ivysaur"                  
# [3] "Venusaur"                  "VenusaurMega Venusaur"   


## Pull out `Type 1` column ##
type_1 <- df_pokemon %>%
    pull(var = `Type 1`)

print(type_1)
# [1] "Grass"    "Grass"    "Grass"    "Grass"    "Fire"     "Fire"    
# [7] "Fire"     "Fire"     "Fire"     "Water"    "Water"    "Water" 


################################################
## Pull a named vector using "name" parameter ##
################################################
named_attack = df_pokemon %>%
    pull(
        var = Attack, # The column to take the values of the vector
        name = Name   # The column to take the name of each value of the vector
    )

print(named_attack)
#             Bulbasaur                   Ivysaur                  Venusaur 
#                    49                        62                        82 
# VenusaurMega Venusaur                Charmander                Charmeleon 
#                   100                        52                        64 

## Meaning:
## Bulbasaur has 49 attack points
## Ivysaur has 62 attack points


#--------------------------------------------------------------#
#-------- Other ways to extract a column as a vector ----------#
#--------------------------------------------------------------#

####################
## Use .$col_name ##
####################

legendary_attack <- df_pokemon %>%
    filter(Legendary == TRUE) %>%
    .$Attack # The "." represents the input data frame from previous pipeline step

print(legendary_attack)
# [1]  85  90 100 110 190 150  85 115  75  90 130 100  50  75  80 100  90 130 100
# [20] 150 150 180 150 180 100 150 180  70  95  75 105 125 120 120  90 160 100 120


###########################################
## Use select() %>% unlist() %>% uname() ##
###########################################
dragon_defense <- df_pokemon %>%
    filter(`Type 2` == "Dragon") %>%
    select(Defense) %>% # select(single_column) still results in a single-column dataframe, not a vector
    unlist() %>%  # unlist() into a vecto
    unname() # then unname() it to return an unnamed vector 

print(dragon_defense)
# [1] 111 105  95  75  50  80 120 100 120 100  50  70  90  90  77 119  35  80

