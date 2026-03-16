#设置工作空间
setwd("E:/wd/20251204/GBD可运行版")
##  Decomposition
#  install.packages("")
library(dplyr)
library(data.table)
library(purrr)
library(tidyr)
library(ggplot2)
library(ggsci)







age2 <- c("<5 years","5-9 years","10-14 years","15-19 years","20-24 years",
"25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
"50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
"75-79 years","80-84 years","85-89 years","90-94 years","95+ years")   ###20个年龄

path = "./GBD_population/"


fileName = dir(path)


fileName



var_name <- c("location_name","sex_name","year","age_id","age_name","val") 


population <- data.frame()



for(k in 1:length(fileName)){
  
  
  data = fread(file = paste(path,fileName[k],sep = "\\"))#  "D:\\学习  工作\\实操\\GBD_population\\IHME-GBD_2021_DATA-dbbfc4d3-1.csv"
  
  
  
  
  population = rbind(population,data)
}
colnames(population)
unique(population$age_name)

fwrite(population,"population.csv")
# 加载必要的R包
library(tidyverse)
library(dplyr)
library(data.table)
# 读取GBD人口数据
GBD_population <- fread("population.csv")
GBD_population=subset(GBD_population,location_name=="Global"&sex_name=="Both")
# 清理年龄字段，移除 "years"
GBD_population$age_name <- gsub(" years", "", GBD_population$age_name)
GBD_population$age_name <- gsub(" months", "", GBD_population$age_name)
GBD_population$age_name <- gsub(" days", "", GBD_population$age_name)
# 汇总人口数据，不分性别，按年龄组进行汇总
combined_population <- GBD_population %>%
  group_by(age_name) %>%
  summarise(total_population = sum(val))
combined_population=subset(combined_population,age_name%in%c("<5","5-9","10-14","15-19","20-24",
                                                             "25-29","30-34","35-39","40-44","45-49",
                                                             "50-54","55-59","60-64","65-69","70-74",
                                                             "75-79","80-84","85-89","90-94","95+"))
combined_population$age_name=factor(combined_population$age_name,levels = c("<5","5-9","10-14","15-19","20-24",
                                                                            "25-29","30-34","35-39","40-44","45-49",
                                                                            "50-54","55-59","60-64","65-69","70-74",
                                                                            "75-79","80-84","85-89","90-94","95+"))
combined_population <- combined_population %>%
  arrange(age_name)
# 计算标准化人口百分比
combined_population <- combined_population %>%
  mutate(std_population = total_population / sum(total_population) * 100)

library(dplyr)
combined_population <- combined_population %>% select(-total_population)
# 保存结果为CSV文件
write.csv(combined_population, "age_stand.csv", row.names = FALSE)

# 输出结果以便检查
print(combined_population)
