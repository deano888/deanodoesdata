library(data.table)
library(tidyverse)

# football-data details
leagues <- c("SP1")
seasons <- c(1920, 2021, 2122, 2223, 2324, 2425)
fd.web <- c("https://www.football-data.co.uk/mmz4281/")  

# get data
datalist <- list()
for (liga in leagues) {
  #print(liga)
  for (next.season in seasons) {
    next.league <- paste0(fd.web, next.season, "/", liga, ".csv")
    #print(next.league)
    next.dt <- fread(next.league)
    #print(head(next.dt))

    # take what we want
    next.dt <- next.dt |> 
      mutate(season = next.season) |> 
      select(season,
             B365H, B365D, B365A,
             PSH, PSD, PSA,
             WHH, WHD, WHA,
             PSCH, PSCD, PSCA
             #VCH, VCD, VCA,
             )
    # add label and add to list
    liga.season <- paste0(liga, ".", next.season)
    datalist[[liga.season]] <- next.dt
    
  }
}
# bind lists into 1
dt <- data.table::rbindlist(datalist, fill = T)

# add OR
dt <- dt |> 
  mutate(B365or = round(1 / (1 / B365H + 1 / B365D + 1 / B365A) * 100, 2)  ) |> 
  mutate(PSor = round(1 / (1 / PSH + 1 / PSD + 1 / PSA) * 100, 2)  ) |> 
  mutate(WHor = round(1 / (1 / WHH + 1 / WHD + 1 / WHA) * 100, 2)  ) |> 
  mutate(PSCLor = round(1 / (1 / PSCH + 1 / PSCD + 1 / PSCA) * 100, 2)  ) 

# group by
dt |> 
  group_by(season) |> 
  summarise(bet365_rtp = mean(B365or, na.rm = T),
            WillHill_rtp = mean(WHor, na.rm = T),
            Pinnacle_rtp = mean(PSor, na.rm = T), 
            Pinnacle_Closing_rtp = mean(PSCLor, na.rm = T))
            
# check latest year
s2425 <- fread("https://football-data.co.uk/mmz4281/2425/SP1.csv")
s2425 <- s2425  |> 
  mutate(b365OR = round(1 / (1 / B365H + 1 / B365D + 1 / B365A) * 100, 2)  ) 
mean(s2425$b365OR)
median(s2425$b365OR)
