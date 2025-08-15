# Tidyverse offers purr and magritrr to create custom functions inside the %>% pipeline
# like .pipe(lambda df: df....) in Python
# This helps execute commands that are not originall support by tidyverse (as example below)

# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

data("mtcars")

# Sample data
input_df <- mtcars

head(input_df)
#                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
# Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
# Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
# Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
# Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
# Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
# Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1


#-----------------------------#
#--------- Example -----------#
#-----------------------------#

# Chain with magrittr and purrr-style lambda
output_df <- input_df %>%
  filter(mpg > 20) %>%
  { 
    x <- . # assign the input dataframe represented by "." to "x"
    colnames(x)[colnames(x) == "cyl"] <- "cylinder"
    x # return the modified dataframe
  }

# {...} a code block that acts like an anonymous function (similar to Python’s lambda df: ...)

# . is the current piped dataframe (filtered df with mpg > 20)
# the symbol . is a placeholder that represents the value being passed along the pipe at that point.

# x <- . to assign it to x as a convenient variable name (you could also just use . directly)

# colnames(x)[colnames(x) == "cyl"] <- "cylinder"
## => this to change the column name "cyl" into "cylinder"
##    without creating new column


head(output_df)
#                 mpg cylinder  disp  hp drat    wt  qsec vs am gear carb
# Mazda RX4      21.0        6 160.0 110 3.90 2.620 16.46  0  1    4    4
# Mazda RX4 Wag  21.0        6 160.0 110 3.90 2.875 17.02  0  1    4    4
# Datsun 710     22.8        4 108.0  93 3.85 2.320 18.61  1  1    4    1
# Hornet 4 Drive 21.4        6 258.0 110 3.08 3.215 19.44  1  0    3    1
# Merc 240D      24.4        4 146.7  62 3.69 3.190 20.00  1  0    4    2
# Merc 230       22.8        4 140.8  95 3.92 3.150 22.90  1  0    4    2