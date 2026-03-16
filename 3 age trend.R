library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df=read.csv("age trend female G C.csv",header = T)
colnames(df)
dim(df)
######## ######## ######## ######## ######## 
## Table1
dfx=df %>% filter(measure_name=="Incidence") %>%   #改为Incidence and DALYs (Disability-Adjusted Life Years)
  filter(location_id %in% c(1)) %>% ##可以改1/6
  filter(year %in% c(2023)) %>% 
  #filter(!sex_name=="Both") %>% 
  filter(cause_name=="HIV/AIDS", !metric_name=="Percent") %>% 
  filter(age_id %in% c(1,5:20,30,31,32,235))



dim(dfx)

#agex=c(1,5:20,30,31,32,235)

dfx=dfx %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                                      paste(age_name, "years"),
                                      age_name))
dfage=dfage %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                                          paste(age_name, "years"),
                                          age_name))


dfid=dfx %>% select(age_id,age_name) %>% distinct(age_id,.keep_all = T) %>%
  left_join(.,dfage) %>% arrange(id)

dfx=left_join(dfx,dfid) %>% filter(!is.na(id))
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))
df1=dfx #%>% filter(age_id %in% agex) %>% mutate(age_name=factor(age_name,levels=x8$age_name))
# Load the ggplot2 package
# First, let's prepare the data by dividing it into two separate data frames: one for Number and one for Rate.
df1_number <- df1 %>% filter(metric_name == "Number") #%>% left_join(.,x8)
df1_rate <- df1 %>% filter(metric_name == "Rate") #%>% left_join(.,x8)

# We will normalize the 'val' for Rate to the same scale as Number for visual purposes.
max_number <- max(df1_number$val)
max_rate <- max(df1_rate$val)
scaling_factor <- max_number / max_rate

# Start the plot
ggplot() +
  # Add the bars for 'Number'
  geom_bar(data = df1_number, aes(x = age_name, y = val, fill = sex_name),
           stat = "identity", position = position_dodge(), color = "black") +
  # Add error bars for 'Number'
  geom_errorbar(data = df1_number, aes(x = age_name, ymin = lower, ymax = upper, group = sex_name),
                position = position_dodge(0.9), width = 0.25) +
  # Add lines for 'Rate'
  geom_line(data = df1_rate, aes(x = age_name, y = val * scaling_factor, group = sex_name, color = sex_name),
            position = position_dodge(0.9)) +
  # Add a ribbon for the 95% CI of 'Rate', ensure alpha is less than 1 for transparency
  # The alpha should be set to make the ribbon visible but not so opaque that it obscures the bars
  geom_ribbon(data = df1_rate, aes(x = age_name, ymin = lower * scaling_factor, ymax = upper * scaling_factor, group = sex_name, fill = sex_name),
              alpha = 0.5, position = position_dodge(width = 0.9)) +  # Ensure ribbons are displayed for rates
  # Set the axis labels and title
  #scale_x_continuous(breaks = x8$id,labels = x8$age_name)+
  labs(x="age",y = "Number of incidence") +
  # Set primary and secondary y-axes
  scale_y_continuous(labels = label_number(unit = "K"),
                     sec.axis = sec_axis(~./scaling_factor, name = " Age-standardised incidence rate per 100 000 population")) +
  # Set colors for the bars and lines
  # Here, we use different shades for the ribbons to match the lines but distinguish from the bars
  scale_fill_manual(values = c("Male" = "skyblue", "Female" = "lightpink"),name = "") +#, labels = c("Male", "Female", "Male CI", "Female CI")) +
  scale_color_manual(values = c("Male" = "blue", "Female" = "red"),name = "") +#, labels = c("Male Rate", "Female Rate")) +
  theme_classic()+
  # Set the theme
  # Set the theme
  theme(
    legend.position = "right",
    axis.text.x = element_text(angle = 65, hjust = 1),
    axis.title.x = element_text(size = 10, face = "bold"),
    axis.title.y = element_text(size = 10, face = "bold"),
    axis.text = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.title = element_text(size = 8)
  )


#################################


ggsave("sex age china.pdf")

ggsave("sex age china.tiff",
       width = 8.7,    # 常见期刊单栏宽度
       height = 6.5,
       dpi = 600,      # 高分辨率
       compression = "lzw")  # TIFF压缩

####################################################################3




















library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())

# 加载数据
load("./data/GBD.Rdata")
df <- read.csv("age trend female G C.csv", header = TRUE)

# 过滤数据 - 只选择女性，两种疾病
dfx <- df %>% 
  filter(measure_name == "Incidence") %>%
  filter(location_id %in% c(6)) %>%  # 全球数据
  filter(year %in% c(2023)) %>%
  filter(sex_name == "Female") %>%  # 只选择女性
  filter(cause_name %in% c("HIV/AIDS", "Sexually transmitted infections excluding HIV")) %>%
  filter(!metric_name == "Percent") %>%
  filter(age_id %in% c(1, 5:20, 30, 31, 32, 235))

# 重命名疾病名称
dfx <- dfx %>%
  mutate(cause_display = case_when(
    cause_name == "Sexually transmitted infections excluding HIV" ~ "other STIs",
    TRUE ~ cause_name
  ))

# 处理年龄名称
dfx <- dfx %>% 
  mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                            paste(age_name, "years"),
                            age_name))

# 假设dfage已经定义，处理年龄顺序
dfage <- dfage %>% 
  mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                            paste(age_name, "years"),
                            age_name))

dfid <- dfx %>% 
  select(age_id, age_name) %>% 
  distinct(age_id, .keep_all = TRUE) %>%
  left_join(., dfage) %>% 
  arrange(id)

dfx <- left_join(dfx, dfid) %>% 
  filter(!is.na(id))

# 设置年龄因子顺序
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))

# 分离Number和Rate数据
df1_number <- dfx %>% filter(metric_name == "Number")
df1_rate <- dfx %>% filter(metric_name == "Rate")

# 计算缩放因子
max_number <- max(df1_number$val)
max_rate <- max(df1_rate$val)
scaling_factor <- max_number / max_rate

# 创建绘图
ggplot() +
  # 添加Number的条形图
  geom_bar(data = df1_number, 
           aes(x = age_name, y = val, fill = cause_display),
           stat = "identity", position = position_dodge(width = 0.9), 
           color = "black") +
  
  # 添加Number的误差条
  geom_errorbar(data = df1_number, 
                aes(x = age_name, ymin = lower, ymax = upper, group = cause_display),
                position = position_dodge(width = 0.9), width = 0.25) +
  
  # 添加Rate的折线图
  geom_line(data = df1_rate, 
            aes(x = age_name, y = val * scaling_factor, 
                group = cause_display, color = cause_display),
            position = position_dodge(width = 0.9)) +
  
  # 添加Rate的置信区间
  geom_ribbon(data = df1_rate, 
              aes(x = age_name, 
                  ymin = lower * scaling_factor, 
                  ymax = upper * scaling_factor, 
                  group = cause_display, 
                  fill = cause_display),
              alpha = 0.3, position = position_dodge(width = 0.9)) +
  
  # 设置坐标轴标签
  labs(x = "Age", y = "Number of incidence") +
  
  # 设置双y轴
  scale_y_continuous(
    labels = label_number(unit = "K"),
    sec.axis = sec_axis(~./scaling_factor, 
                        name = "Age-standardised incidence rate per 100,000 population")
  ) +
  
  # 设置颜色和填充
  scale_fill_manual(
    name = "Disease",
    values = c("HIV/AIDS" = "#FF6B6B", "other STIs" = "#4ECDC4"),
    labels = c("HIV/AIDS", "other STIs")
  ) +
  
  scale_color_manual(
    name = "Disease",
    values = c("HIV/AIDS" = "#C44D58", "other STIs" = "#1A7F7D"),
    labels = c("HIV/AIDS", "other STIs")
  ) +
  
  # 主题设置
  theme_classic() +
  theme(
    legend.position = "right",
    axis.text.x = element_text(angle = 65, hjust = 1, size = 8),
    axis.title.x = element_text(size = 10, face = "bold"),
    axis.title.y = element_text(size = 10, face = "bold"),
    axis.title.y.right = element_text(size = 10, face = "bold"),
    axis.text = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.title = element_text(size = 9, face = "bold"),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3),
    panel.grid.minor.y = element_blank()
  ) +
  
  # 添加图例说明
  guides(
    fill = guide_legend(title = "Disease (Bar & Ribbon)"),
    color = guide_legend(title = "Disease (Line)")
  )