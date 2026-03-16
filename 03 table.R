library(tidyverse)
library(patchwork)
rm(list = ls())
load("./data/GBD.Rdata")
df = read.csv("SDI 21 region relevance.csv", header = TRUE)

######## 筛选数据 ######## 

  dfx = df %>% 
  filter(measure_name == "Prevalence") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>% 
  filter(year == 1990) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name == "HIV/AIDS",
         metric_name == "Rate") %>% 
  arrange(match(location_id, c(1, 6, name_21)))
  #arrange(location_id)  # 按 location_id 排序

dim(dfx)



write.csv(dfx,"hiv 21region prevalence rate 1990.csv",row.names = F)





##############################################################
####val( lower to upper)合并代码

# 假设你的数据框名为 df
df = read.csv("table 2.csv", header = TRUE)
# 1. 将数值列四舍五入为整数
numeric_cols <- c(paste0("val", 1:8), paste0("upper", 1:8), paste0("lower", 1:8))
df[numeric_cols] <- round(df[numeric_cols])

# 2. 创建新的数据框 df-new
df_new <- data.frame(
  location_id = df$location_id,
  location_name = df$location_name
)

# 3. 将每三列合并为一组
for (i in 1:8) {
  # 提取当前组的三个值
  val_col <- paste0("val", i)
  upper_col <- paste0("upper", i)
  lower_col <- paste0("lower", i)
  
  # 创建新的组合列，val与括号内容之间换行
  df_new[[paste0("val", i)]] <- paste(
    df[[val_col]], "\n(", 
    df[[lower_col]], " to ", 
    df[[upper_col]], ")",
    sep = ""
  )
}

# 4. 查看新的数据框
head(df_new)


# 将结果保存为CSV文件
write.csv(df_new, "df-new.csv", row.names = FALSE)

# 或者保存为Excel文件（需要安装writexl包）
# install.packages("writexl")
# library(writexl)
# write_xlsx(df_new, "df-new.xlsx")