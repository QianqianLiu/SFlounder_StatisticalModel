
# This script produces the following in the 'processed' folder
## gsi_yr.csv
## beaufort_msl_yr.csv
## tar_neuse_yr.csv
## roanoke_yr.csv
## wind8_bi_yr.csv

library(dplyr)
library(pracma)
library(readxl)
library(tidyr)

#setwd("/Users/chenxuemei/Documents/research/mine/ongoing/flounder/packaged_code/")
setwd("/Users/kboothomefolder/Google Drive/00_Publications/packaged_code/")

############# gsi ##############
# read gsi
gsi <- read_excel("data/raw/Chen_EN4_T200_GSI_1954_2023_monthly.xlsx")

# month column looks like "1954.01"
gsi <- gsi %>% 
  mutate(Year = round(Month),
         m = 100*(Month - round(Month)))

# yearly gsi
gsi_yr <- gsi %>% 
  group_by(Year) %>% 
  summarise(gsi = mean(GSI),
            .groups = "drop")
write.csv(gsi_yr, "data/processed/gsi_yr.csv", row.names = F)

############# sea level ##############
# yearly mean sea level at Beaufort
# This is monthly data from 1973 May to 2023 July
sl <- read.csv("data/raw/Beaufort_original_water_level.csv")
sl <- sl %>% 
  select(Date, MSL..ft.)
colnames(sl)[2] <- "mean_seal_level"

# create a Year column
sl <- sl %>% 
  mutate(Year = as.numeric(format(as.Date(sl$Date, format = "%Y/%m/%d"), "%Y")))

# yearly mean sea level
sl_year <- sl %>% 
  group_by(Year) %>% 
  summarise(msl = mean(mean_seal_level, na.rm = TRUE))

sl_year <- sl_year %>% 
  mutate(msl_detrend = pracma::detrend(sl_year$msl, tt = "linear"))

write.csv(sl_year, "data/processed/beaufort_msl_yr.csv", row.names = F)

############## river discharge tar-neuse ###############
# data from qianqian
rv <- read.table("data/raw/riv_monthly.txt")
rv$tn_1 <- rv$Jan + rv$Feb
rv$tn_2 <- rv$Mar + rv$Apr
rv$tn_3 <- rv$May + rv$Jun
rv$tn_4 <- rv$Jul + rv$Aug
rv$tn_5 <- rv$Sept + rv$Oct
rv$tn_6 <- rv$Nov + rv$Dec
rv <- select(rv,
             starts_with("tn"))
rv$Year <- rownames(rv)
write.csv(rv, "data/processed/tar_neuse_yr.csv", row.names = F)

############## river discharge roanoke ###############
roanoke <- read.table("data/raw/RoanokeRiver_at_RoanokeRapids_monthly.txt",
                      sep = "\t",
                      skip = 37)
roanoke <- roanoke[, 5:7]
colnames(roanoke) <- c("Year", "month", "rnk")
roanoke <- roanoke %>% 
  mutate(month_marker = ceiling(as.numeric(month)/2))
roanoke_bi <- roanoke %>% 
  group_by(Year, month_marker) %>% 
  summarise(rnk = sum(rnk))
roanoke_bi <- roanoke_bi %>% 
  pivot_wider(names_from = month_marker,
              values_from = rnk)
colnames(roanoke_bi) <- c("Year", "rnk_5", "rnk_6", "rnk_1", "rnk_2", "rnk_3", "rnk_4")
roanoke_bi <- filter(roanoke_bi, Year >= 1976)
write.csv(roanoke_bi, "data/processed/roanoke_yr.csv", row.names = F)

############# wind #######################
wind <- read.table("data/raw/wind_monthly_8sectors_1979to2022_v2.txt")
colnames(wind) <- c("N-NE", "NE-E", "E-SE", "SE-S", "S-SW", "SW-W", "W-NW", "NW-N")


## add year and month columns
n <- nrow(wind)
wind <- wind %>% 
  mutate(Year = 1979 + 0:(n - 1) %/% 12,
         month = (0:(n - 1) %% 12) + 1,
         .before = "N-NE")


## change to bimonthly
wind_bi <- wind %>% 
  mutate(month_marker = ceiling(month/2),
         .before = month)
wind_bi <- select(wind_bi, -month)


wind_bi <- wind_bi %>% 
  group_by(Year, month_marker) %>% 
  summarise(across(everything(), mean),
            .groups = "keep")

## change to yearly
wind_bi_yr <- wind_bi %>% 
  pivot_wider(names_from = month_marker,
              values_from = contains("-"))

write.csv(wind_bi_yr, "data/processed/wind8_bi_yr.csv", row.names = F)

