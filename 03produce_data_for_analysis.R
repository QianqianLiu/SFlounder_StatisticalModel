# This script produces the final data frame for analysis: dateframe_for_analysis.csv
# It has yearly
## COLNUM (JAI), STemp, SSal, STemp_diff, SSal_diff, msl_detrend, gsi, 
## tn_1, tn_2, tn_3, tn_4shifted, tn_5shifted, tn_6shifted
## rnk_1, rnk_2, rnk_3, rnk_4shifted, rnk_5shifted, rnk_6shifted
## wind and its shift

library(dplyr)
library(stringr) #str_sub


#setwd("/Users/chenxuemei/Documents/research/mine/ongoing/flounder/packaged_code/")
setwd("/Users/kboothomefolder/Google Drive/00_Publications/packaged_code/")

jai_t_s <- read.csv("data/processed/JAI_mayjune_temp_sal_pam_yr.csv")
# delete two columns
jai_t_s <- select(jai_t_s, -BTemp, -BSal)

# add temp/sal difference
jai_t_s <- jai_t_s %>% 
  mutate(STemp_diff = c(0, diff(STemp)),
         SSal_diff = c(0, diff(SSal)))

# read wind data and delete redundant wind
# details see notebook 02flounder_chen_add_delete_col.rmd
wind <- read.csv("data/processed/wind8_bi_yr.csv")
wind <- select(wind, -N.NE_2, -N.NE_5, -N.NE_6, -NE.E_5, -S.SW_4, -S.SW_5, -SW.W_6)
add_shift <- function(df){
  jul_dec <- select(df, contains(c("_4", "_5", "_6")))
  colnames(jul_dec) <- str_c(colnames(jul_dec), "shifted")
  jul_dec$Year <- (df$Year[1] + 1):(df$Year[nrow(df)] + 1)
  df_no456 <- select(df, -contains(c("_4", "_5", "_6")))
  dfs <- df_no456
  dfs[nrow(df) + 1, ] <- NA
  dfs[nrow(df) + 1, 1] <- df$Year[nrow(df)] + 1
  dfs <- left_join(dfs, jul_dec, join_by(Year))
}

# add shifted wind
winds <- add_shift(wind)

## beaufort sea level
msl <- read.csv("data/processed/beaufort_msl_yr.csv")
msl <- select(msl, -msl)

## river discharge
tn <- read.csv("data/processed/tar_neuse_yr.csv")
tns <- add_shift(tn)
rnk <- read.csv("data/processed/roanoke_yr.csv")
rnks <- add_shift(rnk)

## GSI
gsi <- read.csv("data/processed/gsi_yr.csv")

# combine everything
df <- left_join(jai_t_s, msl, join_by(Year))
df <- left_join(df, gsi, join_by(Year))
df <- left_join(df, tns, join_by(Year))
df <- left_join(df, rnks, join_by(Year))
df <- left_join(df, winds, join_by(Year))
df <- filter(df, Year >= 1980)

write.csv(df, "data/processed/dataframe_for_analysis.csv", row.names = F)

