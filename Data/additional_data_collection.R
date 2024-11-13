library(tidyverse)
library(dplyr)
library(rvest)

html <- read_html("https://www.census2011.co.in/states.php") %>% 
  html_elements(".alignleft a")

urls <- html_attr(html, "href")
State <- html_text(html)

Population <- numeric(35)
Population_Density <- numeric(35)
Population_Growth <- numeric(35)
Literacy <- numeric(35)
Male_Literacy <- numeric(35)
Female_Literacy <- numeric(35)
Sex_Ratio <- numeric(35)
Child_Sex_Ratio <- numeric(35)
  
for(i in 1:35){
  data <- read_html(paste0("https://www.census2011.co.in", urls[i])) %>% 
    html_table() %>%  .[[3]] %>% 
    .[c(2, 10, 5, 13, 14, 15, 7, 9), 2] %>% 
    unlist()
  
  Population[i] <- gsub(data[1], pattern = ",", replacement = "") %>% as.numeric()
  Population_Density[i] <- gsub(data[2], pattern = ",", replacement = "") %>% as.numeric()
  Population_Growth[i] <- gsub(data[3], pattern = "%", replacement = "") %>% as.numeric()
  Literacy[i] <- gsub(data[4], pattern = "%", replacement = "") %>% as.numeric()
  Male_Literacy[i] <- gsub(data[5], pattern = "%", replacement = "") %>% as.numeric()
  Female_Literacy[i] <- gsub(data[6], pattern = "%", replacement = "") %>% as.numeric()
  Sex_Ratio[i] <- gsub(data[7], pattern = ",", replacement = "") %>% as.numeric()
  Child_Sex_Ratio[i] <- gsub(data[8], pattern = ",", replacement = "") %>% as.numeric()
}

state_data <- data.frame(State, Population, Population_Density, 
                         Population_Growth, Literacy, Male_Literacy, 
                         Female_Literacy, Sex_Ratio, Child_Sex_Ratio)
