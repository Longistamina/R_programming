# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

df_pokemon = read_csv("data_chap_09/pokemon.csv")
head(df_pokemon)

#     `#` Name    `Type 1` `Type 2` Total    HP Attack Defense `Sp. Atk` `Sp. Def`
#   <dbl> <chr>   <chr>    <chr>    <dbl> <dbl>  <dbl>   <dbl>     <dbl>     <dbl>
# 1     1 Bulbas… Grass    Poison     318    45     49      49        65        65
# 2     2 Ivysaur Grass    Poison     405    60     62      63        80        80
# 3     3 Venusa… Grass    Poison     525    80     82      83       100       100
# 4     3 Venusa… Grass    Poison     625    80    100     123       122       120
# 5     4 Charma… Fire     NA         309    39     52      43        60        50
# 6     5 Charme… Fire     NA         405    58     64      58        80        65


#----------------------------------------------------------#
#---- use rename() to change a dataframe column's name ----#
#----------------------------------------------------------#

df_pokemon_renamed <- df_pokemon %>%
    rename(
        Type_1 = `Type 1`,  # new_colname = old_colname
        Type_2 = `Type 2`   # new_colname = old_colname
    )

head(df_pokemon_renamed)

#     `#` Name  Type_1 Type_2 Total    HP Attack Defense `Sp. Atk` `Sp. Def` Speed
#   <dbl> <chr> <chr>  <chr>  <dbl> <dbl>  <dbl>   <dbl>     <dbl>     <dbl> <dbl>
# 1     1 Bulb… Grass  Poison   318    45     49      49        65        65    45
# 2     2 Ivys… Grass  Poison   405    60     62      63        80        80    60
# 3     3 Venu… Grass  Poison   525    80     82      83       100       100    80
# 4     3 Venu… Grass  Poison   625    80    100     123       122       120    80
# 5     4 Char… Fire   NA       309    39     52      43        60        50    65
# 6     5 Char… Fire   NA       405    58     64      58        80        65    80

