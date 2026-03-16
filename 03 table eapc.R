library(tidyverse)
library(patchwork)
rm(list = ls())
load("./data/GBD.Rdata")
df = read.csv("eapc2.csv", header = TRUE)

######## 筛选数据 ######## 

dfx = df %>% 
  filter(measure_name == "Prevalence") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>% 
  #filter(year == 1990) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name == "HIV/AIDS",
         metric_name == "Rate") %>% 
  arrange(match(location_id, c(1, 6, name_21)))
#arrange(location_id)  # 按 location_id 排序

dim(dfx)



write.csv(dfx,"hiv 21region prevalence rate 1990.csv",row.names = F)








#################################################
###EAPC转换为百分数 整理表格

library(dplyr)
df = read.csv("table hiv 21region eapc.csv", header = TRUE)
df_eapc <- df %>%
  mutate(across(c(val1, upper1, lower1, val2, upper2, lower2),
                ~ round(.x * 100, 1))) %>%
  mutate(
    val1 = paste0(val1, "%\n(", lower1, " to ", upper1, ")"),
    val2 = paste0(val2, "%\n(", lower2, " to ", upper2, ")")
  ) %>%
  select(location_id, location_name, val1, val2)

# 查看结果
head(df_eapc)
write.csv(df_eapc,"table hiv 21region eapc new.csv",row.names = F)
