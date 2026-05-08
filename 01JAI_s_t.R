library(sas7bdat)
library(dplyr)

# this script first read the SAS data where each row is a tow/control
# then long/lat info is added to each row using column "Location"
# df_with_geo could be saved as a file
# then we only took out rows in May/June and location is in Pamlico Sound
# finally we created a data frame that is yearly mean of JAI, Temp, Salinity


#setwd("/Users/chenxuemei/Documents/research/mine/ongoing/flounder/packaged_code/")

setwd("/Users/kboothomefolder/Google Drive/00_Publications/packaged_code/")
d120_core_juv <- read.sas7bdat("data/raw/southern_flounder_120_all_juv.sas7bdat") ## for all fish juvenile
df <- d120_core_juv[d120_core_juv$Species == 8857030304, ]

# read coordinates file
# Need to use "fill = TRUE" because every row has different number of spaces.
geo_info <- read.table("data/raw/AppendixB2b.txt", skip = 2, sep = "", 
                       colClasses = rep("character", 18), fill = TRUE)

geo_info <- geo_info[, 2:4]
geo_info <- unique(geo_info) # drop duplicates

df_with_geo <- left_join(df, geo_info, join_by(Location == V2))

colnames(df_with_geo)[22:23] <- c("Lat", "Long")

# convert each numeric column to numeric
numeric_col <- c(3, 4, 8, 9, 14:23)
df_with_geo[, numeric_col] <- sapply(df_with_geo[, numeric_col], as.numeric)

lat_d <- as.numeric(substr(as.character(df_with_geo$Lat), 1, 2))
lat_m <- as.numeric(substr(as.character(df_with_geo$Lat), 3, 4))
lat_s <- as.numeric(substr(as.character(df_with_geo$Lat), 5, 6))
long_d <- as.numeric(substr(as.character(df_with_geo$Long), 1, 2))
long_m <- as.numeric(substr(as.character(df_with_geo$Long), 3, 4))
long_s <- as.numeric(substr(as.character(df_with_geo$Long), 5, 6))

df_with_geo <- df_with_geo %>% 
  mutate(LAT = lat_d + lat_m/60 + lat_s/3600,
         LONG = -long_d - long_m/60 - long_s/3600,
         .after = Long)

# only consider pamlico sound and May + June
df_with_geo_pamlico <- df_with_geo %>% 
  filter(LONG > -77.25,
         Month %in% c(5, 6))

# only select JAI, Temp, Sal
df_jts <- df_with_geo_pamlico %>% 
  select(Year, COLNUM, STemp, BTemp, SSal, BSal)

# compute yearly average of COLNUM, STEMP, BTEMP, SSal, BSal
# all control numbers are unique
# one row is one control/tow
df_jts_year <- df_jts %>% 
  group_by(Year) %>% 
  summarise(across(everything(), ~ mean(.x, na.rm = TRUE) ))

write.csv(df_jts_year, "data/processed/JAI_mayjune_temp_sal_pam_yr.csv", row.names = F)
