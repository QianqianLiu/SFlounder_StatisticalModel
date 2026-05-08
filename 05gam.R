
library(ggplot2)
library(mgcv)
library(stringr)

#setwd("/Users/chenxuemei/Documents/research/mine/ongoing/flounder/packaged_code/")
setwd("/Users/kboothomefolder/Google Drive/00_Publications/packaged_code/")
df <- read.csv("data/processed/dataframe_for_analysis.csv")


candidates <- read.table("results/candidate_features.txt")
candidates <- candidates$V1 # variable names?

# use gam model to further select features # leave kval at 3
fs_str <- paste("s(", candidates, ", k = 3, bs = 'ts')", collapse = "+", sep = "")
gam_select <- gam(as.formula(paste("COLNUM + 1  ~ ", fs_str)), 
             data = df,
             method = "REML",
             select = TRUE, # select the double penalty method if true
             family = gaussian(link = "log"))
gs <- summary(gam_select)

pvals <- gs$s.table[,'p-value'] # sort candidate features by p-value

# sig_pvals looks like ["s(SSal)","s(SSal_diff)","s(msl_detrend)", ...]
sig_pvals <- rownames(gs$s.table)[pvals < 1e-2] # significant p values

# extract the strings inside ()
features_final <- str_sub(sig_pvals, 3, -2)
# features_final = c("SSal","SSal_diff","msl_detrend","tn_2","rnk_4shifted",
# "N.NE_1","NE.E_1","E.SE_2","SE.S_1","SE.S_3")

# set up the function for the next GAM fit
gam_function <- function(feature_set, kval = 3){ # was orig. k=6
  # use full data set
  # no more selection = TRUE
  fs_str <- paste("s(", feature_set, ", k = ", kval, ",bs = 'tp')", collapse = "+", sep = "")
  gam_m <- gam(as.formula(paste("COLNUM + 1  ~ ", fs_str)), 
                  data = df,
                  method = "REML",
                  family = gaussian(link = "log"))
  return(gam_m)
}

gam_full <- gam_function(features_final)
gam_full_summary <- summary(gam_full)
write.csv(gam_full_summary$s.table, "results/gam_full_table.csv")
# Right now, final results are with k=6 
######### testing MSE ###########
uncw_blue <- rgb(15, 44, 88, maxColorValue = 255)
uncw_yellow <- rgb(243, 196, 66, maxColorValue = 255)
uncw_teal <- rgb(57, 130, 132, maxColorValue = 255)
gam_mse <- function(df, features, train_ratio = 2/3, kval = 3){ # originally 6
  fs_str <- paste("s(", features, ", k = ", kval, ",bs = 'tp')", collapse = "+", sep = "")
  t_len <- floor(nrow(df)*train_ratio)
  gam_m <- gam(as.formula(paste("COLNUM + 1  ~ ", fs_str)), 
               data = df[1:t_len,],
               method = "REML",
               family = gaussian(link = "log"))
  
  error <- predict(gam_m, newdata = df[-(1:t_len),], type = "response")-1 - df[-(1:t_len), 'COLNUM']
  mse <- mean(error^2)
  p <- ggplot() +
    geom_line(data = df, mapping = aes(x = Year, y = COLNUM)) +
    geom_point(data = df, mapping = aes(x = Year, y = COLNUM, color = "true value")) +
    geom_line(mapping = aes(x = df$Year[1:t_len], y = fitted(gam_m)-1 , color = "fitted"),) +
    geom_point(mapping = aes(x = df$Year[1:t_len], y = fitted(gam_m)-1 ), color = uncw_yellow) +
    geom_line(mapping = aes(x = df$Year[-(1:t_len)], y = predict(gam_m, newdata = df[-(1:t_len),], type = "response")-1 , color = "predicted"), ) +
    geom_point(mapping = aes(x = df$Year[-(1:t_len)], y = predict(gam_m, newdata = df[-(1:t_len),], type = "response")-1), color = uncw_teal) +
    scale_x_continuous(breaks = seq(df$Year[1], df$Year[nrow(df)], 5)) +
    scale_color_manual(values = c(uncw_yellow, uncw_teal, "black")) +
    labs(y = "JAI",
         colour = "",
         title = "GAM Model",
         subtitle = paste("Test MSE:", round(mse, 2)))+
    theme(axis.text.x = element_text(size = 12)) 
  
  return(list(plot = p, mse = mse))
}



######### sensitivity analysis #########
gam_full_mse <- gam_mse(df, features_final)
##### delete "msl_detrend"
gam_m_msld <- gam_function(features_final[-3])
gam_m_msld_s <- summary(gam_m_msld)
gam_m_msld_mse <- gam_mse(df, features_final[-3])$mse
##### delete "SSal_diff"
gam_m_sd <- gam_function(features_final[-2])
gam_m_sd_s <- summary(gam_m_sd)
gam_m_sd_mse <- gam_mse(df, features_final[-2])$mse
##### delete "rnk_4shifted"
gam_m_rnk <- gam_function(features_final[-5])
gam_m_rnk_s <- summary(gam_m_rnk)
gam_m_rnk_mse <- gam_mse(df, features_final[-5])$mse
##### delete "SE.S_1"
gam_m_s <- gam_function(features_final[-9], kval = 5)
gam_m_s_s <- summary(gam_m_s)
gam_m_s_mse <- gam_mse(df, features_final[-9], kval = 3)$mse

models_sum <- list(gam_full_summary, gam_m_msld_s, gam_m_sd_s, gam_m_rnk_s, gam_m_s_s)
sensitivity_table <- data.frame(
  "Adj_R2" = sapply(models_sum, `[[`, "r.sq"),
  "Deviance_explained" = sapply(models_sum, `[[`, "dev.expl"),
  "AIC" = sapply(list(gam_full, gam_m_msld, gam_m_sd, gam_m_rnk, gam_m_s),AIC),
  "test_MSE" = c(gam_full_mse$mse, gam_m_msld_mse, gam_m_sd_mse,
                 gam_m_rnk_mse, gam_m_s_mse),
  row.names = paste('drop', c('none', features_final[c(3,2,5,9)]))
)

write.csv(sensitivity_table, "results/sensitivity_table.csv")

######### plot test/prediction result ########
lm_plot <- function(df, features, train_ratio = 2/3){
  fs_str <- paste(features, collapse = "+", sep = "")
  t_len <- floor(nrow(df)*train_ratio)
  lm_m <- lm(as.formula(paste("COLNUM  ~ ", fs_str)), 
             data = df[1:t_len,]
  )
  
  error <- predict(lm_m, newdata = df[-(1:t_len),], type = "response") - df[-(1:t_len), 'COLNUM']
  mse <- mean(error^2)
  p <- ggplot() +
    geom_line(data = df, mapping = aes(x = Year, y = COLNUM)) +
    geom_point(data = df, mapping = aes(x = Year, y = COLNUM, color = "true value")) +
    geom_line(mapping = aes(x = df$Year[1:t_len], y = fitted(lm_m) , color = "fitted")) +
    geom_point(mapping = aes(x = df$Year[1:t_len], y = fitted(lm_m)), color = uncw_yellow) +
    geom_line(mapping = aes(x = df$Year[-(1:t_len)], y = predict(lm_m, newdata = df[-(1:t_len),], type = "response") , color = "predicted"), ) +
    geom_point(mapping = aes(x = df$Year[-(1:t_len)], y = predict(lm_m, newdata = df[-(1:t_len),], type = "response")), color = uncw_teal) +
    scale_x_continuous(breaks = seq(df$Year[1], df$Year[nrow(df)], 5)) +
    scale_color_manual(values = c(uncw_yellow, uncw_teal, "black")) +
    labs(y = "JAI",
         colour = "",
         title = paste("Linear Regression Model"),
         subtitle = paste("Test MSE:", round(mse, 2))) +
    theme(axis.text.x = element_text(size = 12)) 
  
  return(list(plot = p, mse = mse))
}



linear_m <- lm_plot(df, features_final)


get_legend <- function(myggplot){
  tmp <- ggplot_gtable(ggplot_build(myggplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)
}

library(gridExtra)
legend <- get_legend(linear_m$plot)
#finalp <- grid.arrange(linear_m$plot + theme(legend.position = "none") +
              # labs(title = "a) Linear Regression Model"), 
             #gam_full_mse$plot+theme(legend.position="none")+
               #labs(title = "b) GAM Model"), 
             #legend,  
             #nrow = 1, 
             #widths = c(2.3, 2.3, 0.5))
#ggsave("results/gam_mse.jpg", finalp, width = 12, height = 5)

finalp <- grid.arrange(linear_m$plot + theme(legend.position = "none") +
                         labs(title = "a) Linear Regression Model"), 
                       gam_full_mse$plot + theme(legend.position = "none") +
                         labs(title = "b) GAM Model"), 
                       legend,  
                       nrow = 3,
                       heights = c(2.3, 2.3, 0.5))
ggsave("results/gam_mse.jpg", finalp, width = 6, height = 10)


