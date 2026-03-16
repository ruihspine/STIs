
# 加载必要的R包
library(tidyverse)
library(dplyr)
library(data.table)
# 读取GBD人口数据
GBD_population <-read.csv("GBD_population-2.csv")
GBD_population=subset(GBD_population,location_name=="Global"&sex_name=="Female")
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
write.csv(combined_population, "age_stand global female 15-49.csv", row.names = FALSE)

# 输出结果以便检查
print(combined_population)
