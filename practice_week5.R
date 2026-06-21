#练习题一
#1. 使用 ggplot2 包中的 mpg 数据集，分析不同汽车类别 class 的数量分布。
#要求：
#- 统计每种汽车类别包含的车型数量
#- 至少选择两种不同的图形展示统计结果
#- 根据类别数量或比例调整类别的展示顺序（比如从高到低）

#练习题二
#2. 使用 ggplot2 包中的 mpg 数据集，选择两种汽车类别，例如 compact 和 suv，比较它们的城市油耗 cty 分布。
#建议：
#- 自行选择合理的直方图组距或核密度带宽，不能只完全依赖默认参数。


#======================================================
#练习题一
#======================================================
library(dplyr)
library(ggplot2)
library(treemapify)
str(mpg)

##使用条形图统计每种汽车类别的包含的车型数量
ggplot(mpg, aes(x = class)) +
  geom_bar() +
  labs(title = "Count of Car Classes",
       y= "Count", x = "Car class")

##排序后的水平条形图，根据类别数量从高到低排序
class_count <- mpg %>%
  count(class)
  
ggplot(class_count, aes(x = reorder(class, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Count of Car Classes",
    x = "Car Class",
    y = "Count"
  )

##使用饼图统计每种汽车类别的包含的车型数量
class_prop <- mpg %>%
  count(class) %>%
  mutate(
    prop = n / sum(n),
    label = paste0(round(prop * 100, 1), "%")
  )
ggplot(class_prop, aes(x = "", y = prop, fill = class)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5)
  ) +
  labs(
    title = "Pie Chart: Car Class Proportion",
    x = NULL,
    y = NULL,
    fill = "Car Class") +
  theme_void()

##排序后的饼图
class_prop <- mpg %>%
  count(class) %>%
  mutate(
    prop = n / sum(n),
    label = paste0(round(prop * 100, 1), "%")
  ) %>%
  arrange(desc(prop)) %>%
  mutate(class = factor(class, levels = class))
  

ggplot(class_prop, aes(x = "", y = prop, fill = class)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5)
  ) +
  labs(
    title = "Pie Chart: Car Class Proportion",
    x = NULL,
    y = NULL,
    fill = "Car Class") +
  theme_void()

##使用树形图统计每种汽车类别的包含的车型数量
ggplot(class_count, aes(area = n, fill = class, label = class)) +
  geom_treemap() +
  geom_treemap_text(
    place = "centre",
    grow = TRUE
  ) +
  labs(title = "Count of Car Classes")

#=====================================================
#练习题二
#=====================================================
#直方图compact vs suv
mpg_two <- mpg %>%
  filter(class %in% c("compact", "suv"))
ggplot(mpg_two, aes(x = cty, fill = class)) +
  geom_histogram(
    binwidth = 2,
    position = "identity",
    alpha = 0.6,
    color = "white"
  ) +
  labs(
    title = "City MPG Distribution: compact VS suv",
    x = "Cty",
    y = "Count",
    fill = "Car Class"
  ) +
  theme_minimal()


#直方图 compact VS midsize
mpg_two <- mpg %>%
  filter(class %in% c("compact", "midsize"))
ggplot(mpg_two, aes(x = cty, fill = class)) +
  geom_histogram(
    binwidth = 2,
    position = "identity",
    alpha = 0.6,
    color = "white"
  ) +
  labs(
    title = "City MPG Distribution: compact VS midsize",
    x = "Cty",
    y = "Count",
    fill = "Car Class"
  ) +
  theme_minimal()

#核密度图compact vs suv
mpg_two <- mpg %>%
  filter(class %in% c("compact", "suv"))
ggplot(mpg_two, aes(x = cty, fill = class, color = class)) +
  geom_density(
    bw = 2,
    alpha = 0.4,
  ) +
  labs(
    title = "Density Plot of City MPG: compact VS suv",
    x = "Cty",
    y = "Density",
    fill = "Car Class",
    color = "Car Class"
  ) +
  theme_minimal()

#核密度图 compact VS midsize
mpg_two <- mpg %>%
  filter(class %in% c("compact", "midsize"))
ggplot(mpg_two, aes(x = cty, fill = class, color = class)) +
  geom_density(
    bw = 2,
    alpha = 0.4,
  ) +
  labs(
    title = "Density Plot of City MPG: compact VS midsize",
    x = "Cty",
    y = "Density",
    fill = "Car Class",
    color = "Car Class"
  ) +
  theme_minimal()

#核密度图修改bw和alpha， compact VS midsize
mpg_two <- mpg %>%
  filter(class %in% c("compact", "midsize"))
ggplot(mpg_two, aes(x = cty, fill = class, color = class)) +
  geom_density(
    bw = 1.5,
    alpha = 0.3,
  ) +
  labs(
    title = "Density Plot of City MPG: compact VS midsize",
    x = "Cty",
    y = "Density",
    fill = "Car Class",
    color = "Car Class"
  ) +
  theme_minimal()

savehistory(file = paste0("practice_week5_R_history_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".Rhistory"))
