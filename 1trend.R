library(tidyverse)
library(scales)
df=read.csv("trend 2.csv",header = T)
colnames(df)


######## ######## ######## ######## ######## 
## Table1
df1=df %>% filter(measure_name=="Prevalence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="Sexually transmitted infections excluding HIV") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
 # filter(sex_name=="Both") 


ggplot(df1, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  geom_point(aes(color = location_name,linetype=location_name)) +
  #facet_wrap(~ sex_name, scales = 'free') +
  theme_classic()+
labs(y = "Age-standardized prevalence rates of other STIs per 100 000 population")  # 将纵坐标标题改为 "Prevalence number"

ggsave("STIs prevalence rate.pdf",width = 8,height = 6,dpi = 300)
#上面更换不同疾病类型及不同指标进行 绘制不同三点趋势图



df1=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="HIV/AIDS") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
  #filter(sex_name=="Both") 

dfx=df1 %>% filter(location_id==1)

ggplot(dfx, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  #facet_wrap(~ sex_name, scales = 'free') +
  theme_classic() +
  scale_y_continuous(labels = label_number(unit = "K")) +
  scale_x_continuous(breaks = seq(min(dfx$year, na.rm = TRUE), max(dfx$year, na.rm = TRUE), by = 3)) + 
  labs(x = "Year", y ="Age standard", color = "", linetype = "") +
  guides(color = guide_legend(title = "", nrow = 1), 
         linetype = guide_legend(title = "", nrow = 1)) +
  theme(strip.background = element_blank(),
        legend.position="top")




### 1. 按照不同地区分面
dfx=df1 #%>% filter(location_id==1)
ggplot(dfx, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  facet_wrap(~ location_name, scales = 'free') +
  theme_classic() +
  scale_y_continuous(labels = label_number(unit = "K")) +
  scale_x_continuous(breaks = seq(min(dfx$year, na.rm = TRUE), max(dfx$year, na.rm = TRUE), by = 5)) + 
  labs(x = "Year", y ="Age-standardized incidence rates of HIV/AIDS per 100 000 population", color = "", linetype = "") +
  guides(color = guide_legend(title = "", nrow = 1), 
         linetype = guide_legend(title = "", nrow = 1)) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 8),
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        legend.position = "top")


ggsave("trend hiv 7Q FK incidence rate.pdf",width = 8,height = 6,dpi = 300)

### 1. 按照不同地区分面
dfx=df1 #%>% filter(location_id==1)
ggplot(dfx, aes(x = year, y = val, fill = location_name)) +
  geom_histogram(stat = "identity", position = "dodge") +
  facet_wrap(~ location_name, scales = 'free') +
  theme_classic() +
  scale_y_continuous(labels = label_number(unit = "K")) +
  scale_x_continuous(breaks = seq(min(dfx$year, na.rm = TRUE), max(dfx$year, na.rm = TRUE), by = 5)) + 
  labs(x = "Year", y ="Age-standardized incidence rates of HIV/AIDS per 100 000 population", color = "", linetype = "") +
  guides(color = guide_legend(title = "", nrow = 1), 
         linetype = guide_legend(title = "", nrow = 1)) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 8),
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        legend.position = "none")


ggsave("trend hiv 7Q FK incidence rate zhuzhaung.pdf",width = 8,height = 6,dpi = 600)




df1=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="Sexually transmitted infections excluding HIV") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
#filter(sex_name=="Both") 

dfx=df1 #%>% filter(location_id==1)
ggplot(dfx, aes(x = year, y = val, fill = location_name)) +
  geom_histogram(stat = "identity", position = "dodge") +
  facet_wrap(~ location_name, scales = 'free') +
  theme_classic() +
  scale_y_continuous(labels = label_number(unit = "K")) +
  scale_x_continuous(breaks = seq(min(dfx$year, na.rm = TRUE), max(dfx$year, na.rm = TRUE), by = 5)) + 
  labs(x = "Year", y ="Age-standardized incidence rates of other STIs per 100 000 population", color = "", linetype = "") +
  guides(color = guide_legend(title = "", nrow = 1), 
         linetype = guide_legend(title = "", nrow = 1)) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 8),
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        legend.position = "none")


ggsave("trend other STIs 7Q FK incidence rate zhuzhaung.pdf",width = 8,height = 6,dpi = 600)













df=read.csv("trend 3.csv",header = T)
colnames(df)
df1=df %>% filter(measure_name=="Prevalence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="Sexually transmitted infections excluding HIV") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
# filter(sex_name=="Both") 


ggplot(df1, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  geom_point(aes(color = location_name,linetype=location_name)) +
  #facet_wrap(~ sex_name, scales = 'free') +
  theme_classic()+
  labs(y = "Age-standardized prevalence rates of other STIs per 100 000 population")  # 将纵坐标标题改为 "Prevalence number"

ggsave("STIs prevalence rate.pdf",width = 8,height = 6,dpi = 300)
#上面更换不同疾病类型及不同指标进行 绘制不同三点趋势图



df1=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="HIV/AIDS") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
#filter(sex_name=="Both") 

dfx=df1 %>% filter(location_id==1)

ggplot(dfx, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  #facet_wrap(~ sex_name, scales = 'free') +
  theme_classic() +
  scale_y_continuous(labels = label_number(unit = "K")) +
  scale_x_continuous(breaks = seq(min(dfx$year, na.rm = TRUE), max(dfx$year, na.rm = TRUE), by = 3)) + 
  labs(x = "Year", y ="Age standard", color = "", linetype = "") +
  guides(color = guide_legend(title = "", nrow = 1), 
         linetype = guide_legend(title = "", nrow = 1)) +
  theme(strip.background = element_blank(),
        legend.position="top")

