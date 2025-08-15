# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv")
head(df_pokemon)


#----------------------------#
#-------- select() ----------#
#----------------------------#

# select() selects columns based on column names or indices

# select columns whose indices are 2, 5, 7 and 8
df_pokemon_sub = select(df_pokemon, c(2, 5, 7, 8))
head(df_pokemon_sub)

# using %>% to select column based on names
df_pokemon_sub = df_pokemon %>%
  select(c("Name", "Type 1", "Total", "Legendary"))

head(df_pokemon_sub)


####### reorder column using select() ######
df_pokemon_sub_reorder = df_pokemon %>%
  select(c("Name", "Type 1", "Total", "Legendary")) %>%
  select(c(Name, Total, `Type 1`, Legendary)) # Reorder column
                                              # use `Type 1` because it has space character

head(df_pokemon_sub_reorder)
  

head(df_pokemon_sub)


#----------------------------------------------------------#
#----------- select(-colname_1, -colname_2, ...) ----------#
#----------------------------------------------------------#

# select(~colname_1, ~colname_2, ...) will select all columns except specific ones

# ATTENTION: "-" not "~"

df_pokemon_no_types <- df_pokemon %>%
  select(-`Type 1`, -`Type 2`) # exclude `Type 1` and `Type 2` columns

head(df_pokemon_no_types)


#-------------------------------#
#-------- select_if() ----------#
#-------------------------------#

# select_if() selects columns based on a condition (predicate function)
# select_if(data, predicate_function)

# select_if() with is.numeric as predicate function to get the numeric columns only
df_pokemon_sub = df_pokemon %>%
  select_if(is.numeric)

head(df_pokemon_sub)
str(df_pokemon_sub) #Have only numeric columns