# 第七章 基本统计分析 - RStudio 可运行整理版

rm(list = ls())
options(stringsAsFactors = FALSE)
options(repos = c(CRAN = "https://cloud.r-project.org"))

# -------------------------------------------------------------------------
# 0. 自动安装并加载本章需要的扩展包
# -------------------------------------------------------------------------

required_packages <- c(
  "Hmisc",
  "pastecs",
  "psych",
  "dplyr",
  "carData",
  "ggplot2",
  "vcd",
  "gmodels",
  "ggm",
  "polycor",
  "MASS"
)

install_and_load_packages <- function(packages) {
  missing_packages <- packages[
    !vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
  ]

  if (length(missing_packages) > 0) {
    message("检测到以下包尚未安装，将自动安装：")
    message(paste(missing_packages, collapse = ", "))

    install.packages(missing_packages, dependencies = TRUE)
  }

  still_missing <- packages[
    !vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
  ]

  if (length(still_missing) > 0) {
    stop(
      "以下包安装失败或仍无法加载，请检查网络、CRAN 镜像或 R 版本后重试：",
      paste(still_missing, collapse = ", ")
    )
  }

  invisible(
    lapply(
      packages,
      function(pkg) {
        suppressPackageStartupMessages(
          library(pkg, character.only = TRUE)
        )
      }
    )
  )

  message("所有需要的包已安装并加载完成。")
}

install_and_load_packages(required_packages)

section <- function(title) {
  cat("\n", paste(rep("=", 70), collapse = ""), "\n", sep = "")
  cat(title, "\n")
  cat(paste(rep("=", 70), collapse = ""), "\n", sep = "")
}


# -------------------------------------------------------------------------
# 7.1 描述性统计分析
# -------------------------------------------------------------------------

myvars <- c("mpg", "hp", "wt")
head(mtcars[myvars])
summary(mtcars[myvars])

# 自定义描述性统计函数
mystats <- function(x, na.omit = FALSE) {
  if (na.omit) {
    x <- x[!is.na(x)]
  }

  n <- length(x)
  m <- mean(x)
  s <- sd(x)

  skew <- if (is.na(s) || s == 0) {
    NA_real_
  } else {
    sum((x - m)^3 / s^3) / n
  }

  kurtosis <- if (is.na(s) || s == 0) {
    NA_real_
  } else {
    sum((x - m)^4 / s^4) / n - 3
  }

  return(c(n = n, mean = m, stdev = s, skew = skew, kurtosis = kurtosis))
}

sapply(mtcars[myvars], mystats)

# Hmisc 包中的 describe()
Hmisc::describe(mtcars[myvars])

# pastecs 包中的 stat.desc()
pastecs::stat.desc(mtcars[myvars])

# psych 包中的 describe()
psych::describe(mtcars[myvars])


# -------------------------------------------------------------------------
# 7.1.3 分组计算描述性统计量
# -------------------------------------------------------------------------


dstats <- function(x) sapply(x, mystats)

by(mtcars[myvars], mtcars$am, dstats)

dstats_na <- function(x) sapply(x, mystats, na.omit = TRUE)

by(
  mtcars[myvars],
  list(
    Transmission = mtcars$am,
    Engine = mtcars$vs
  ),
  FUN = dstats_na
)


# -------------------------------------------------------------------------
# 7.1.4 使用 dplyr 汇总数据
# -------------------------------------------------------------------------



data("Salaries", package = "carData")

# 397 名教授薪水的中位数和范围
Salaries %>%
  summarise(
    med = median(salary),
    min = min(salary),
    max = max(salary)
  )

# 不同性别和级别的教授数量、薪水中位数和范围
# 原文代码中缺少 Salaries %>%，且 summarise() 中少了一个逗号，这里已修正。
Salaries %>%
  group_by(rank, sex) %>%
  summarise(
    n = dplyr::n(),
    med = median(salary),
    min = min(salary),
    max = max(salary),
    .groups = "drop"
  )

# 不同性别和级别的平均任职年限、博士毕业后的平均年限
# carData::Salaries 中对应变量名是 yrs.service 和 yrs.since.phd。
Salaries %>%
  group_by(rank, sex) %>%
  summarise(
    mean_yrs_service = mean(yrs.service),
    mean_yrs_since_phd = mean(yrs.since.phd),
    .groups = "drop"
  )


# -------------------------------------------------------------------------
# 7.1.5 描述性统计结果的可视化
# -------------------------------------------------------------------------



# 原文中 mydata 是示例数据名；这里补充一个可运行的示例数据框。
set.seed(123)
mydata <- data.frame(
  score = c(rnorm(50, mean = 75, sd = 10), rnorm(50, mean = 82, sd = 12)),
  group = factor(rep(c("A组", "B组"), each = 50)),
  gender = factor(sample(c("男", "女"), size = 100, replace = TRUE)),
  result = factor(sample(c("通过", "未通过"), size = 100, replace = TRUE))
)

hist(mydata$score, main = "Histogram of Score", xlab = "Score")
boxplot(score ~ group, data = mydata, main = "Score by Group", xlab = "Group", ylab = "Score")
plot(density(mydata$score, na.rm = TRUE), main = "Density of Score", xlab = "Score")

ggplot(mydata, aes(x = group, y = score)) +
  geom_boxplot() +
  labs(title = "Score by Group", x = "Group", y = "Score")


# -------------------------------------------------------------------------
# 7.2 频数表和列联表
# -------------------------------------------------------------------------



table(mydata$gender)
prop.table(table(mydata$gender))
table(mydata$gender, mydata$result)

data("Arthritis", package = "vcd")

# 一维列联表
mytable <- with(Arthritis, table(Improved, useNA = "ifany"))
mytable

prop.table(mytable)
prop.table(mytable) * 100

# 二维列联表
mytable <- xtabs(~ Treatment + Improved, data = Arthritis)
mytable

margin.table(mytable, 1)
prop.table(mytable, 1)

margin.table(mytable, 2)
prop.table(mytable, 2)

prop.table(mytable)

addmargins(mytable)
addmargins(prop.table(mytable))
addmargins(prop.table(mytable, 1), 2)

# 使用 gmodels::CrossTable()
gmodels::CrossTable(Arthritis$Treatment, Arthritis$Improved)

# 多维列联表
mytable_3d <- xtabs(~ Treatment + Sex + Improved, data = Arthritis)
mytable_3d

ftable(mytable_3d)
margin.table(mytable_3d, 1)
margin.table(mytable_3d, 2)
margin.table(mytable_3d, 3)
margin.table(mytable_3d, c(1, 3))

# 原文中 ftabel() 为拼写错误，这里改为 ftable()。
ftable(prop.table(mytable_3d, c(1, 2)))
ftable(addmargins(prop.table(mytable_3d, c(1, 2)), 3))


# -------------------------------------------------------------------------
# 7.2.2 独立性检验
# -------------------------------------------------------------------------


mytable <- xtabs(~ Treatment + Improved, data = Arthritis)
chisq.test(mytable)

mytable_sex <- xtabs(~ Improved + Sex, data = Arthritis)
chisq.test(mytable_sex)

fisher.test(mytable)

mytable_3d <- xtabs(~ Treatment + Improved + Sex, data = Arthritis)
mantelhaen.test(mytable_3d)


# -------------------------------------------------------------------------
# 7.2.3 相关性度量
# -------------------------------------------------------------------------



mytable <- xtabs(~ Treatment + Improved, data = Arthritis)
vcd::assocstats(mytable)

# Cohen's kappa 示例：用于两个评判者分类结果的一致性评价。
rating_table <- matrix(
  c(10, 2, 1,
    3, 12, 2,
    1, 2, 15),
  nrow = 3,
  byrow = TRUE
)
dimnames(rating_table) <- list(
  Rater1 = c("低", "中", "高"),
  Rater2 = c("低", "中", "高")
)

# vcd 包中计算 kappa 的函数是 Kappa()。
vcd::Kappa(rating_table)


# -------------------------------------------------------------------------
# 7.3 相关分析
# -------------------------------------------------------------------------


states <- as.data.frame(state.x77[, 1:6])

cov(states)
cor(states)
cor(states, method = "spearman")

# 非方形相关矩阵
x <- states[, c("Population", "Income", "Illiteracy", "HS Grad")]
y <- states[, c("Life Exp", "Murder")]
cor(x, y)

# 偏相关
colnames(states)

partial_r <- ggm::pcor(c(1, 5, 2, 3, 6), cov(states))
partial_r

# q 是控制变量个数；n 是样本量。
ggm::pcor.test(partial_r, q = 3, n = nrow(states))

# 混合型相关矩阵示例
set.seed(123)
mixed_data <- data.frame(
  numeric_var = rnorm(100),
  ordinal_var = ordered(sample(c("低", "中", "高"), 100, replace = TRUE))
)
polycor::hetcor(mixed_data)


# -------------------------------------------------------------------------
# 7.3.2 相关性的显著性检验
# -------------------------------------------------------------------------



cor.test(states[, "Illiteracy"], states[, "Murder"])

psych::corr.test(states, use = "complete")

# psych::r.test() 示例：检验单个相关系数是否显著。
r_value <- cor(states$Illiteracy, states$Murder)
psych::r.test(n = nrow(states), r12 = r_value)


# -------------------------------------------------------------------------
# 7.3.3 相关关系的可视化
# -------------------------------------------------------------------------


plot(
  states[, "Illiteracy"],
  states[, "Murder"],
  main = "Illiteracy and Murder",
  xlab = "Illiteracy",
  ylab = "Murder"
)

pairs(states)


# -------------------------------------------------------------------------
# 7.4 t 检验
# -------------------------------------------------------------------------



data("UScrime", package = "MASS")

# 7.4.1 独立样本 t 检验
t.test(Prob ~ So, data = UScrime)
t.test(Prob ~ So, data = UScrime, var.equal = TRUE)

# 单侧检验示例：检验非南方州的 Prob 是否小于南方州。
with(UScrime, t.test(Prob[So == 0], Prob[So == 1], alternative = "less"))

# 比例变量转换示例
UScrime$Prob_odds <- UScrime$Prob / (1 - UScrime$Prob)
UScrime$Prob_logit <- log(UScrime$Prob / (1 - UScrime$Prob))
UScrime$Prob_arcsin <- asin(UScrime$Prob)
UScrime$Prob_arcsin_sqrt <- asin(sqrt(UScrime$Prob))

# 7.4.2 非独立样本/配对样本 t 检验
with(UScrime, t.test(U1, U2, paired = TRUE))


# -------------------------------------------------------------------------
# 7.5 组间差异的非参数检验
# -------------------------------------------------------------------------



# 7.5.1 两组独立：Wilcoxon 秩和检验
with(UScrime, by(Prob, So, median))
wilcox.test(Prob ~ So, data = UScrime)

# 7.5.1 两组配对：Wilcoxon 符号秩检验
with(UScrime, wilcox.test(U1, U2, paired = TRUE))


# -------------------------------------------------------------------------
# 7.5.2 多于两组的比较
# -------------------------------------------------------------------------



states_region <- data.frame(
  state.region = state.region,
  state.x77
)

# 参数方法：ANOVA
anova_fit <- aov(Illiteracy ~ state.region, data = states_region)
summary(anova_fit)

# 非参数方法：Kruskal-Wallis 检验
kruskal.test(Illiteracy ~ state.region, data = states_region)

# 多组两两比较：用 pairwise.wilcox.test() 替代原文中的 wmc()，避免依赖不明确函数。
pairwise.wilcox.test(
  states_region$Illiteracy,
  states_region$state.region,
  p.adjust.method = "holm"
)

# 非独立多组：Friedman 检验
# 原文只有函数格式，这里补充一个可运行的重复测量示例。
set.seed(123)
friedman_data <- data.frame(
  subject = factor(rep(1:10, each = 3)),
  method = factor(rep(c("A", "B", "C"), times = 10)),
  score = c(
    rnorm(10, 70, 5),
    rnorm(10, 75, 5),
    rnorm(10, 78, 5)
  )
)

friedman.test(score ~ method | subject, data = friedman_data)


# -------------------------------------------------------------------------
# 7.6 组间差异的可视化
# -------------------------------------------------------------------------


boxplot(
  Illiteracy ~ state.region,
  data = states_region,
  main = "Illiteracy by Region",
  xlab = "Region",
  ylab = "Illiteracy"
)

boxplot(
  Illiteracy ~ state.region,
  data = states_region,
  notch = TRUE,
  main = "Notched Boxplot of Illiteracy by Region",
  xlab = "Region",
  ylab = "Illiteracy"
)

ggplot(states_region, aes(x = state.region, y = Illiteracy)) +
  geom_boxplot() +
  labs(
    title = "Illiteracy by Region",
    x = "Region",
    y = "Illiteracy"
  )


