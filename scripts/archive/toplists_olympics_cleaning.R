library(tidyverse)
library(janitor)
library(huxtable)
library(readxl)

## load files 
setwd("C:\\Users\\reb\\OneDrive\ -\ Colostate\\Thesis\\InternationalProject\\")

rawexcel <- "Combined_Times.xlsx"
sheet_names <- excel_sheets(path = rawexcel)
rawdata <- lapply(sheet_names, function(x) read_excel(path = rawexcel, sheet = x)) |> 
  bind_rows( .id = "df")  # create array of the raw data files

cleandata <- rawdata |> 
  rename(Results.Score = `Results Score`) |> 
  mutate(Gender = str_extract(URL, "(women|men)"),
         Event = str_extract(URL, "(100-metres|1500-metres)"),
         Year = str_extract(URL, "20[0-9][0-9]")) |>
  mutate(Date = as.Date(as.numeric(Date), origin = "1899-12-30")) |> 
  fill(Gender, Event, Year) |> 
  select(Year, Event, Gender, Rank, Mark, WIND, Competitor, DOB, Nat, Pos, Venue, Date, Results.Score)
  
olympic <- cleandata |> 
  filter((Venue=="Estádio Olímpico, Rio de Janeiro (BRA)" &
         Date %in% c("2016-08-13","2016-08-12")) | 
           (Venue=="National Stadium, Tokyo (JPN)" &
              Date %in% c("2021-07-30","2021-07-31"))) |> 
  group_by(Nat, Event, Gender, Year) |> 
  filter(Mark == min(Mark))

olympic |> 
  ungroup() |> 
  select(Nat,Year,Event,Gender,Mark) |> 
  distinct() |> 
  count(Nat) |> 
  arrange(-n) 

worlds <- cleandata |> 
  filter(Venue=="Nemzeti Atlétikai Központ, Budapest (HUN)" &
           Date %in% c("2023-08-20","2023-08-21")) |> 
  group_by(Nat, Event, Gender, Year) |> 
  filter(Mark == min(Mark))
  