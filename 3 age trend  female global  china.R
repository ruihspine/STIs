library(tidyverse)
library(patchwork)
library(scales)
library(ggsci)  # 用于科学配色

rm(list = ls())
load("./data/GBD.Rdata")
df <- read.csv("age trend female G C.csv", header = TRUE)

# 定义绘图函数
create_age_trend_plot <- function(data, cause_filter, location_filter, y_label, panel_label) {
  # 数据筛选和处理
  dfx <- data %>%
    filter(measure_name == "Incidence") %>%
    filter(location_id %in% location_filter) %>%
    filter(year %in% 2023) %>%
    filter(cause_name == cause_filter, !metric_name == "Percent") %>%
    filter(age_id %in% c(1, 5:20, 30, 31, 32, 235)) %>%
    mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                              paste(age_name, "years"),
                              age_name))
  
  # 确保有数据
  if (nrow(dfx) == 0) {
    stop(paste("No data found for", cause_filter, "in location", location_filter))
  }
  
  # 处理年龄顺序
  dfid <- dfx %>%
    select(age_id, age_name) %>%
    distinct(age_id, .keep_all = TRUE) %>%
    left_join(dfage, by = c("age_id", "age_name")) %>%
    arrange(id)
  
  dfx <- left_join(dfx, dfid, by = c("age_id", "age_name")) %>%
    filter(!is.na(id))
  
  dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))
  
  # 分离Number和Rate数据
  df_number <- dfx %>% filter(metric_name == "Number")
  df_rate <- dfx %>% filter(metric_name == "Rate")
  
  # 计算缩放因子
  max_number <- max(df_number$val, na.rm = TRUE)
  max_rate <- max(df_rate$val, na.rm = TRUE)
  scaling_factor <- max_number / max_rate
  
  # 创建图形
  p <- ggplot() +
    # 条形图（Number）- 调整宽度
    geom_bar(data = df_number,
             aes(x = age_name, y = val),
             stat = "identity", 
             fill = "#0073C2FF",  # 固定颜色，不使用图例
             width = 0.6,  # 控制条形宽度
             color = "black", 
             linewidth = 0.2) +
    # 误差线
    geom_errorbar(data = df_number,
                  aes(x = age_name, ymin = lower, ymax = upper),
                  width = 0.2,
                  linewidth = 0.3,
                  color = "black") +
    # 折线图（Rate）
    geom_line(data = df_rate,
              aes(x = age_name, y = val * scaling_factor, group = 1),
              color = "#EFC000FF",  # 固定颜色，不使用图例
              linewidth = 0.8) +
    # 置信区间
    geom_ribbon(data = df_rate,
                aes(x = age_name, 
                    ymin = lower * scaling_factor, 
                    ymax = upper * scaling_factor,
                    group = 1),
                fill = "#EFC000FF",  # 固定颜色
                alpha = 0.2) +
    # 添加ABCD面板标签 - 调整到相对位置
    annotate("text", x = 1, y = Inf, label = panel_label,
             size = 5, fontface = "bold", hjust = 0, vjust = 1.5) +
    # 坐标轴和标签
    labs(
      x = "Age Group",
      y = y_label
    ) +
    # 双Y轴
    scale_y_continuous(
      labels = label_number(scale = 1e-3, suffix = "K"),
      expand = expansion(mult = c(0, 0.05)),
      sec.axis = sec_axis(~./scaling_factor, 
                          name = "Age standardized incidence rate per 100,000",
                          labels = label_number())
    ) +
    # 主题设置
    theme_minimal(base_size = 10) +
    theme(
      axis.title = element_text(size = 10, face = "bold"),
      axis.title.y.right = element_text(color = "#EFC000FF", size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 8),
      axis.text.y = element_text(size = 8),
      axis.text.y.right = element_text(color = "#EFC000FF", size = 8),
      legend.position = "none",
      panel.grid.major = element_line(linewidth = 0.2, color = "grey90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(fill = NA, color = "grey70", linewidth = 0.3),
      plot.margin = margin(10, 10, 10, 10),
      axis.line = element_line(color = "black", linewidth = 0.3),
      plot.tag.position = c(0, 1)  # 设置标签位置为左上角
    ) +
    # 设置x轴范围，确保ABCD标签可见
    coord_cartesian(xlim = c(0.5, length(levels(dfx$age_name)) + 0.5), clip = "off")
  
  return(p)
}

# 创建四幅图
P1 <- create_age_trend_plot(df, "HIV/AIDS", 1, 
                            "Incidence number of HIV/AIDS, Global", "A")
P2 <- create_age_trend_plot(df, "Sexually transmitted infections excluding HIV", 1, 
                            "Incidence number of other STIs, Global", "B")
P3 <- create_age_trend_plot(df, "HIV/AIDS", 6, 
                            "Incidence number of HIV/AIDS, China", "C")
P4 <- create_age_trend_plot(df, "Sexually transmitted infections excluding HIV", 6, 
                            "Incidence number of other STIs, China", "D")

# 组合图形（不添加标题）
combined_plot <- (P1 + P2) / (P3 + P4) +
  plot_layout(guides = 'collect')

# 显示图形
print(combined_plot)

# 保存高质量图形
ggsave("Figure_Combined.pdf", 
       plot = combined_plot,
       width = 12, 
       height = 10,
       device = "pdf")

ggsave("Figure_Combined.tiff",
       plot = combined_plot,
       width = 12,
       height = 10,
       dpi = 600,
       compression = "lzw",
       bg = "white")

# 可选：分别保存每个子图
ggsave("P1_HIV_Global.pdf", P1, width = 6, height = 5)
ggsave("P2_STI_Global.pdf", P2, width = 6, height = 5)
ggsave("P3_HIV_China.pdf", P3, width = 6, height = 5)
ggsave("P4_STI_China.pdf", P4, width = 6, height = 5)