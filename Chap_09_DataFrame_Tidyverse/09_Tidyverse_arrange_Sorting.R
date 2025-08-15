# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv") %>%
  select(Name, `Type 1`, `Type 2`, Total, HP, Attack, Defense)

head(df_pokemon)


#-----------------------------------------#
#------------- arrange() -----------------#
#-----------------------------------------#

# arrange() is used to sort rows of a data frame (or tibble) by the values of one or more columns.

### sort Total column ascending
df_pokemon_asc <- df_pokemon %>%
  arrange(Total)

head(df_pokemon_asc)


### sort Total column descending
df_pokemon_desc <- df_pokemon %>%
  arrange(desc(Total))

head(df_pokemon_desc)


### sort multiple columns
df_pokemon_sort_mult <- df_pokemon %>%
  arrange(Total, desc(HP), Attack, desc(Defense)) # first one Total has the highest priority

head(df_pokemon_sort_mult)