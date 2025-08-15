# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv")
head(df_pokemon)


#-------------------------------#
#--------- filter() ------------#
#-------------------------------#

# filter() helps select rows satisfying specific conditions
# filter(input_df, conditon_1, condition_2, ...)
# input_df %>% filter(condition_1, condition_2)

# Filter rows where total range from [500, 600]
df_pokemon_500_600 = df_pokemon %>%
  filter((Total >= 500) & (Total <= 600)) # must be Total - NOT "Total"

head(df_pokemon_500_600)
str(df_pokemon_500_600)


## Note: if the column name has space character, 
## then put them in like this `column name` (like SQL)
df_pokemon_grass_poison = df_pokemon %>%
  filter((`Type 1` == "Grass") & `Type 2` == "Poison") # must be `Type 1` - NOT "Type 1"

head(df_pokemon_grass_poison)
str(df_pokemon_grass_poison)

# Filter rows where Attack > Defense
df_pokemon_atk_dfs = df_pokemon %>%
  filter(Attack > Defense)

head(df_pokemon_atk_dfs)
dim(df_pokemon_atk_dfs)


#----------------------------------------------#
#---------- filter(!condition) ----------------#
#----------------------------------------------#

# filter(!condition) will filter the rows where the condition(s) is not satisfied (exclusive filter)

# Exclude Fire AND Flying types (both)
df_pokemon %>% filter(!(`Type 1` == "Fire" & `Type 2` == "Flying"))

# Exclude Fire OR Water types (either)
df_pokemon %>% filter(!(`Type 1` == "Fire" | `Type 1` == "Water"))

# More readable with %in%
df_pokemon %>% filter(!(`Type 1` %in% c("Fire", "Water")))
