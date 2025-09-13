library(tidyverse)
library(stringr)

setwd("C:/Users/reb/OneDrive - Colostate/Thesis/InternationalProject/")

rawdata <- lapply(list.files(path="data/raw/", pattern="*.csv"), function (f){
    read.csv(paste("data/raw/",f,sep=""),
             colClasses = c(
               "Mark"="character"
             )) %>% 
    mutate(Gender = str_to_title(str_extract(f, "(women|men)")),
           Event = str_to_title(str_extract(f, "([0-9]+k?m|marathon)")),
           Year = as.numeric(str_extract(f,"[12][9012][0-9][0-9]")))
  }) %>% 
  bind_rows()

convert_time <- Vectorize(function(time){
  time <- gsub(" ","",time)
  t<-str_split(time, ":")
  #print(length(t[[1]]))

  time = 0
  for(i in 1:length(t[[1]])){
    time = time +(as.numeric(t[[1]][i]) * (60 ^ (length(t[[1]])-i)))
  }
  time
})

convert_time("1:5:09.76")

data <- rawdata %>% 
  rename(Mark.raw = Mark) %>% 
  mutate(
    Mark.note = str_extract(Mark.raw, "[a-z\\*!\\#]"),
    Mark = convert_time(str_extract(Mark.raw,"[0-9:\\.]+"))) %>% 
  select(Rank, Mark.raw, Mark, Mark.note, everything())

write.csv(data, "data/interim/toplists_all_clean.csv", row.names = F)
  