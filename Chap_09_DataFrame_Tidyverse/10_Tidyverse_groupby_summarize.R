# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv")
head(df_pokemon)


#---------------------------------------------#
#------- group_by() and summarize() ----------#
#---------------------------------------------#

# group_by() and summarize() (or summarise() in British spelling) are commonly used to 
## group data by one or more variables 
## and then compute summary statistics for each group.

## This is like .groupby() then .agg(aggregate_function) in Python pandas

df_pokemon_summary = df_pokemon %>%
  group_by(`Type 1`) %>% #Group pokemon df by `Type 1` variable
  summarize(
    count = n(), # n() gives the current group size
    mean_Atk = mean(Attack, na.rm = T), # remove NA is TRUE
    median_Atk = median(Attack, na.rm = T),
    mean_Def = mean(Defense, na.rm = T),
    median_Def = median(Defense, na.rm = T)
  )
# the "count", "mean_Atk", ... will be added as new columns of the summarized dataframe

head(df_pokemon_summary)


############################################################
## group_by() with multiple categorical variables/columns ##
############################################################

df_pokemn_multigroupby = df_pokemon %>%
  group_by(`Type 1`, `Type 2`) %>%
  summarise(
    count = n(),
    mean_Atk = mean(Attack, na.rm = T),
    mean_Def = mean(Defense, na.rm = T)
  )
# the "count", "mean_Atk", ... will be added as new columns of the grouped dataframe

head(df_pokemn_multigroupby)