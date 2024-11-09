## install.packages("tidyverse")
## install.packages("dplyr")
## install.packages("rvest")


library(tidyverse)
library(dplyr)
library(rvest)


## Creating vectors that will contain the tables and links
table_data <- vector("list", 22)
dist_url_list <- vector("list", 22)

for(i in 1:22)
{
  ## Extracting first table from all the 22 pages
  dat <- read_html(paste0("https://www.census2011.co.in/district.php?page=",i))
  table <- html_table(dat)
  table_data[[i]] <- table[[1]]
  
  ## Extracting urls of each district from current page
  dist_url_list[[i]] <- html_elements(dat, ".alignleft a") %>% 
    html_attr("href")
  
  ## There was one extra link for each district, so removing them
  index_len <- length(dist_url_list[[i]])/2
  index <- numeric(index_len)
  
  for (j in 1:index_len) {
    index[j] <- 2*j - 1
  }
  dist_url_list[[i]] <- dist_url_list[[i]][index]
}

## Combining all 22 tables into a single table and deleting first column
comb_table <- bind_rows(table_data)%>%select(-`#`)

## Getting all the district urls in a vector
dist_url <- unlist(dist_url_list)
dist_url <- paste0("https://www.census2011.co.in", dist_url)


## Making empty numeric vectors for additional columns in the dataset
population_density <- numeric(640)
child_sex_ratio <- numeric(640)
male_literacy <- numeric(640)
female_literacy <- numeric(640)

## Extracting data for all the additional columns
for (i in 1:640) {
  extra_data <- read_html(dist_url[i]) %>% 
    html_table() %>% 
    .[[3]] %>% .[c(8, 11, 13, 14),2] %>% unlist()
  
  population_density[i] <- extra_data[1]
  child_sex_ratio[i] <- as.numeric(extra_data[2])
  male_literacy[i] <- as.numeric(extra_data[3]) 
  female_literacy[i] <- as.numeric(extra_data[4])
}


## Adding the columns to the dataset
comb_table$`Population Density` <- gsub(population_density, pattern = ",", replacement = "") %>% 
  as.numeric()
comb_table$`Male Literacy` <- male_literacy
comb_table$`Female Literacy` <- female_literacy
comb_table$`Child Sex Ratio` <- child_sex_ratio


## Converting some character columns into numeric in the dataset
comb_table$Population <- gsub(comb_table$Population, pattern = ",", replacement = "") %>% 
  as.numeric()

comb_table$Growth <- sapply(comb_table$Growth, strsplit, split = " ") %>% 
  sapply(function(a) a[[1]][1]) %>% as.numeric()


## Collecting district codes and adding it to the dataset
district_code_list <- read.csv("https://raw.githubusercontent.com/nishusharma1608/India-Census-2011-Analysis/refs/heads/master/india-districts-census-2011.csv")[,c(1,4)]

merged_table <- merge(comb_table, district_code_list, by = "Population")


## Arranging table in alphabetical order of state and then districts
district_data  <- merged_table %>% arrange(State,District) %>% 
  rename(`Sex Ratio` = `Sex-Ratio`) %>% 
  rename(`District Code` = District.code) %>% 
  rename(`Population Growth` = Growth) %>% 
  relocate(Population, .after = State) %>% 
  relocate(`Sex Ratio`, .before = `Child Sex Ratio`) %>% 
  relocate(`Population Density`, .after = Population) %>% 
  relocate(`District Code`, .after = State)
