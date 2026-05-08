library(leaps)

#setwd("/Users/chenxuemei/Documents/research/mine/ongoing/flounder/packaged_code/")
setwd("/Users/kboothomefolder/Google Drive/00_Publications/packaged_code/")

df_e <- read.csv("data/processed/dataframe_for_analysis.csv")


## record features that has pretty high correlations
df_cor <- cor(df_e[, -1])
top_correlation <- df_cor["COLNUM", names(sort(abs(df_cor["COLNUM", -1]), decreasing = TRUE)[1:10])]
write.table(top_correlation, "results/top_correlation.txt")

n <- 10
# the following takes about 3 minutes to run
reg_best <- regsubsets(COLNUM ~ ., data = df_e, nvmax = n, force.out ="Year",
                       method = "exhaustive", really.big = T)
reg_best_sum <- summary(reg_best)
features1 <- colnames(reg_best_sum$outmat)[colSums(reg_best_sum$outmat == "*") > 0]

# the following takes about 4 minutes to run
reg_log_best <- regsubsets(1/(COLNUM + 1) ~ ., data = df_e, nvmax = n, force.out ="Year",
                           method = "exhaustive", really.big = T)
reg_log_best_sum <- summary(reg_log_best)
features2 <- colnames(reg_log_best_sum$outmat)[colSums(reg_log_best_sum$outmat == "*") > 0]

features <- union(features1, features2)
write.table(features, "results/candidate_features.txt", row.names = F, col.names = F)
