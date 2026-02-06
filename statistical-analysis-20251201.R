# 專案設定 ----

# 載入套件
library(fst)
library(data.table)
library(tableone)
library(ggplot2)
library(pROC)
library(rpart)
library(rpart.plot)
library(survival)
library(survminer)
library(survey)
library(cmprsk)
library(MatchIt)



# 讀取資料 ----
setwd("D:/classroom/2025衛福部R軟體NHIRD分析初階課程/statistical-analysis/data")
dt_cgm <- as.data.table(read_fst("cgm_data.fst"))



# 資料描述 ----

# 資料樣貌
head(dt_cgm)

# 描述性統計
summary(dt_cgm)

# CGM user vs non-user背景特性比較
rs_t1 <- CreateTableOne(
  data = dt_cgm,
  strata = "cgm",
  vars = c("age", "male", "index_year", "glucose_t0", "hba1c_t0", "htn", "ckd", "cirrhosis"),
  factorVars = c("male", "index_year", "htn", "ckd", "cirrhosis"),
  test = F
)

print(rs_t1, smd = T)

print(rs_t1, smd = T, nonnormal = c("glucose_t0", "hba1c_t0"))



# 數值資料 ----

# 直方圖 histogram
summary(dt_cgm$hba1c_t0)
rs_hist <- ggplot(dt_cgm, aes(x = hba1c_t0, fill = cgm, color = cgm)) + 
  geom_histogram(alpha = 0.5, position = "identity") + 
  stat_bin(breaks = seq(from = 6.4, to = 8, by = 0.1))+
  scale_x_continuous(breaks = seq(from = 6.4, to = 8, by = 0.2)) +
  scale_fill_manual(values=c("mistyrose", "skyblue"))
rs_hist

# 盒鬚圖 box plot
summary(dt_cgm$age)

rs_box <- ggplot(dt_cgm, aes(y = age, x = cgm, fill = cgm)) + 
  geom_boxplot() +
  scale_fill_manual(values=c("mistyrose", "skyblue"))
rs_box

# 小提琴圖 violin plot
summary(dt_cgm$glucose_t0)
rs_violin <- ggplot(dt_cgm, aes(x = cgm, y = glucose_t0, fill = cgm)) + 
  geom_violin() +
  scale_fill_manual(values=c("mistyrose", "skyblue")) +
  scale_y_continuous(breaks = seq(from = 110, to = 140, by = 5))
rs_violin

# 散佈圖 scatter plot
rs_scatter <- ggplot(dt_cgm, aes(x = hba1c_t0, y = hba1c_1y)) + 
  geom_point()
rs_scatter

# 皮爾森r相關係數 Pearson's r correlation coefficient
with(dt_cgm, cor.test(hba1c_t0, hba1c_1y,  method = "pearson", use = "complete.obs"))

# 獨立樣本 t 檢定 independent t-test 
summary(dt_cgm[cgm == 0]$glucose_change)
summary(dt_cgm[cgm == 1]$glucose_change)

var.test(glucose_change ~ cgm, data = dt_cgm)
t.test(glucose_change ~ cgm, data = dt_cgm, var.equal = TRUE)

# 無母數分析 Wilcoxon rank sum test / Mann–Whitney U test
wilcox.test(glucose_change ~ cgm, data = dt_cgm)

# 成對樣本 t 檢定 paired t-test 
with(dt_cgm[cgm == 0], t.test(glucose_t0, glucose_1y, paired = T))
with(dt_cgm[cgm == 1], t.test(glucose_t0, glucose_1y, paired = T))

# 無母數分析 Wilcoxon signed-rank test
wilcox.test(dt_cgm$glucose_t0, dt_cgm$glucose_1y, paired = T)

# 變異數分析 ANOVA
rs_anova <- aov(glucose_t0 ~ factor(index_year), data = dt_cgm)
summary(rs_anova)
TukeyHSD(rs_anova)

# 共變異數分析 ANCOVA
rs_ancova_1 <- aov(glucose_t0 ~ factor(index_year) + age, data = dt_cgm)
summary(rs_ancova_1)

rs_ancova_2 <- aov(glucose_t0 ~ factor(index_year) + factor(sex), data = dt_cgm)
summary(rs_ancova_2)

# 一般線性回歸 linear regression
rs_reg_linear <- lm(glucose_change ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm)
summary(rs_reg_linear)
summary(rs_reg_linear)$r.squared



# 類別資料 ----

# 長條圖 bar plot
rs_bar_data <- dt_cgm[, .(sub_count = .N), by = .(index_year, cgm)][order(index_year, cgm)]
rs_bar_data
rs_bar <- ggplot(data = rs_bar_data, aes(x = index_year, y = sub_count, fill = cgm)) +
  geom_bar(stat="identity", color="black") +
  scale_fill_manual(values=c("mistyrose", "skyblue"))
rs_bar

# 圓餅圖 pie chart
rs_pie_data <- as.data.table(with(dt_cgm, table(index_year)))
print(rs_pie_data)
rs_pie <- ggplot(rs_pie_data, aes(x = "", y = N, fill = index_year)) +
  geom_bar(stat = "identity") +
  coord_polar("y", start = 0) +
  theme_void()
rs_pie

# 次數分析表 frequency table
table(dt_cgm$index_year)
prop.table(table(dt_cgm$index_year))

# 次數分析交叉表 cross table
rs_crosstab <- with(dt_cgm, table(index_year, cgm))
print(rs_crosstab)
prop.table(rs_crosstab, margin = 2)

# 卡方檢定 chi-square test
rs_chisq <- chisq.test(rs_crosstab)
print(rs_chisq)

# 期望值 expected value
print(rs_chisq$expected)

# logistic迴歸 logistic regression
rs_reg_logistic <- glm(ot_hypog_1y ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm, family = binomial("logit"))
summary(rs_reg_logistic)

# 將迴歸係數轉換成OR
rs_reg_logistic_tab_coefs <- summary(rs_reg_logistic)$coefficients
rs_reg_logistic_tab_names <- rownames(rs_reg_logistic_tab_coefs)
rs_reg_logistic_tab <- data.table(
  or_names = rs_reg_logistic_tab_names,
  or_point = exp(rs_reg_logistic_tab_coefs[, "Estimate"]),
  or_lower = exp(rs_reg_logistic_tab_coefs[, "Estimate"] - 1.96 * rs_reg_logistic_tab_coefs[, "Std. Error"]),
  or_upper = exp(rs_reg_logistic_tab_coefs[, "Estimate"] + 1.96 * rs_reg_logistic_tab_coefs[, "Std. Error"]),
  p_value  = rs_reg_logistic_tab_coefs[, "Pr(>|z|)"]
)
print(rs_reg_logistic_tab[or_names == "cgm1"])

# ROC曲線及曲線下面積 ROC & AUROC
dt_cgm$ps_hypog_1y <- predict(rs_reg_logistic, type = "response")
summary(dt_cgm$ps_hypog_1y)
rs_roc <- roc(dt_cgm$ot_hypog_1y, dt_cgm$ps_hypog_1y)
auc(rs_roc)
rs_roc_best_coords <- coords(rs_roc, "best", ret = c("threshold", "sensitivity", "specificity"), best.method = "youden")
print(rs_roc_best_coords)
plot(rs_roc, col = "blue", main = "ROC Curve for Logistic Regression")

# 決策樹
rs_tree <- rpart(cgm ~ age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, 
                 data = dt_cgm, 
                 method = "class")
rpart.plot(rs_tree)
# 預測類型
# 預測類型在節點內的比例
# 節點人數佔全體樣本的比例



# 次數資料 ----

# 次數分析表 frequency table
table(dt_cgm$ct_hypog)
with(dt_cgm, table(ct_hypog, cgm))

# Poisson regression
rs_reg_poisson <- glm(ct_hypog ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm, family = poisson("log"))
summary(rs_reg_poisson)

# 將迴歸係數轉換成IRR
rs_reg_poisson_tab_coefs <- summary(rs_reg_poisson)$coefficients
rs_reg_poisson_tab_names <- rownames(rs_reg_poisson_tab_coefs)
rs_reg_poisson_tab <- data.table(
  irr_names = rs_reg_poisson_tab_names,
  irr_point = exp(rs_reg_poisson_tab_coefs[, "Estimate"]),
  irr_lower = exp(rs_reg_poisson_tab_coefs[, "Estimate"] - 1.96 * rs_reg_poisson_tab_coefs[, "Std. Error"]),
  irr_upper = exp(rs_reg_poisson_tab_coefs[, "Estimate"] + 1.96 * rs_reg_poisson_tab_coefs[, "Std. Error"]),
  p_value  = rs_reg_poisson_tab_coefs[, "Pr(>|z|)"]
)
print(rs_reg_poisson_tab[irr_names == "cgm1"])



# 存活資料 ----

# 總人數、總事件數、總追蹤人年、發生率
rs_incidence_death <- dt_cgm[, .(totN = .N, totOT = sum(ot_death), totFT = sum(ft_death), totIR = ((sum(ot_death) / sum(ft_death)) * 1000)), by = .(cgm)][order(cgm)]
rs_incidence_death

rs_incidence_hypog <- dt_cgm[, .(totN = .N, totOT = sum(ot_hypog), totFT = sum(ft_hypog), totIR = ((sum(ot_hypog) / sum(ft_hypog)) * 1000)), by = .(cgm)][order(cgm)]
rs_incidence_hypog

# KM存活分析圖 KM survival plot
rs_kmplot_model <- survfit(Surv(ft_hypog, ot_hypog) ~ cgm, data = dt_cgm)

rs_kmplot <- ggsurvplot(fit = rs_kmplot_model, data = dt_cgm, legend.title = "CGM", risk.table = T)
rs_kmplot

# KM存活分析圖 KM survival plot (美化版)
rs_kmplot <- ggsurvplot(
  fit = rs_kmplot_model,               # 模型參數
  data = dt_cgm,                       # 代入資料
  ylim = c(0.5, 1), break.y.by = 0.1,  # y軸的範圍與間距
  xlim = c(0, 7), break.x.by = 2,      # x軸的範圍與間距
  pval = TRUE, pval.coord = c(4, 0.6), # 呈現log-rank test及座標
  palette = c("blue", "red"),          # 線條的顏色
  censor = F,                          # 不要呈現censor的符號
  legend.title = "CGM",                # 標籤標題
  legend.labs = c("Non-user", "User"), # 標籤文字
  risk.table = T,                      # 風險集人數
  risk.table.height = 0.3)             # 風險集佔據畫面的高度比例
rs_kmplot

# Cox迴歸 Cox regression
rs_reg_cox <- coxph(Surv(ft_hypog, ot_hypog) ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm)
summary(rs_reg_cox)
cox.zph(rs_reg_cox)

# 競爭風險迴歸 Fine‐Gray Competing risk regression
with(dt_cgm, table(ot_hypog, cgm))
with(dt_cgm, table(ot_hypog_crr, cgm))

rs_reg_crr_ft <- dt_cgm$ft_hypog
rs_reg_crr_ot <- dt_cgm$ot_hypog_crr
rs_reg_crr_cv <- as.matrix(dt_cgm[, .(cgm, age, male, index_year_2019, index_year_2020, glucose_t0, hba1c_t0, htn, ckd, cirrhosis)])
rs_reg_crr <- crr(rs_reg_crr_ft, rs_reg_crr_ot, rs_reg_crr_cv)
summary(rs_reg_crr)



# 傾向分數 ----

# 建立模型 modeling
rs_psmodel <- glm(cgm ~ age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm, family = binomial("logit"))
summary(rs_psmodel)

# 預測傾向分數 prediction
dt_cgm$ps <- predict(rs_psmodel, type = "response")
summary(dt_cgm$ps)

# 檢視傾向分數分布 distribution of PS
ggplot(dt_cgm, aes(x = ps, fill = cgm)) +
  geom_histogram(
    position = "identity", alpha = 0.5, 
    breaks = seq(from = 0, to = 1, by = 0.05), binwidth = 0.05, color = "black") +
  scale_x_continuous("Propensity score", limits = c(0, 1), breaks = seq(from = 0, to = 1, by = 0.2)) +
  scale_y_continuous("Frequency", limits = c(0, 2000), breaks = seq(from = 0, to = 2000, by = 500)) +
  labs(fill = "Treatment") +
  theme(
    legend.justification = c("left", "top"), 
    legend.position = c(0.80, .95))



# 傾向分數配對 PS matching PSM ----

# 直接進行配對
dt_cgm_psm <- matchit(cgm ~ age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm, caliper = 0.2, ratio = 1, discard = "treated")
dt_cgm_psm <- match.data(dt_cgm_psm)

# 再次檢視傾向分數分布
ggplot(dt_cgm_psm, aes(x = ps, fill = cgm)) +
  geom_histogram(
    position = "identity", alpha = 0.5, 
    breaks = seq(from = 0, to = 1, by = 0.05), binwidth = 0.05, color = "black") +
  scale_x_continuous("Propensity score", limits = c(0, 1), breaks = seq(from = 0, to = 1, by = 0.2)) +
  scale_y_continuous("Frequency", limits = c(0, 200), breaks = seq(from = 0, to = 200, by = 50)) +
  labs(fill = "Treatment") +
  theme(
    legend.justification = c("left", "top"), 
    legend.position = c(0.80, .95))

# 再次分析Table 1
rs_t1_psm <- CreateTableOne(
  data = dt_cgm_psm,
  strata = "cgm",
  vars = c("age", "sex", "index_year", "glucose_t0", "hba1c_t0", "htn", "ckd", "cirrhosis"),
  factorVars = c("sex", "index_year", "htn", "ckd", "cirrhosis"),
  test = F
)

print(rs_t1_psm, smd = T)

# 再次分析Cox regression
rs_reg_cox_psm <- coxph(Surv(ft_hypog, ot_hypog) ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm_psm)
summary(rs_reg_cox_psm)

summary(rs_reg_cox)



# 逆治療機率加權(IPTW) ----

# 複製資料
dt_cgm_iptw <- copy(dt_cgm)

# 計算iptw
dt_cgm_iptw <- dt_cgm_iptw[cgm == 1, `:=`(iptw = mean(dt_cgm_iptw$cgm == 1) * (1 / ps))]
dt_cgm_iptw <- dt_cgm_iptw[cgm == 0, `:=`(iptw = mean(dt_cgm_iptw$cgm == 0) * (1 / (1 - ps)))]

# 平均值約為1
summary(dt_cgm_iptw$iptw)

# 處理極端值
# dt_cgm_iptw <- dt_cgm_iptw[10 <= iptw, `:=`(iptw = 10)]
# summary(dt_cgm_iptw$iptw)

# survey design
dt_cgm_iptw_design <- svydesign(ids = ~ 1, data = dt_cgm_iptw, weights = ~ iptw)

rs_t1_iptw <- svyCreateTableOne(
  data = dt_cgm_iptw_design,
  strata = "cgm",
  vars = c("age", "sex", "index_year", "glucose_t0", "hba1c_t0", "htn", "ckd", "cirrhosis"),
  factorVars = c("sex", "index_year", "htn", "ckd", "cirrhosis"),
  test = F
)

print(rs_t1_iptw, smd = T)

# 再次分析Cox regression
rs_reg_cox_iptw <- coxph(Surv(ft_hypog, ot_hypog) ~ cgm + age + male + index_year_2019 + index_year_2020 + glucose_t0 + hba1c_t0 + htn + ckd + cirrhosis, data = dt_cgm_iptw, weights = iptw, robust = T)
summary(rs_reg_cox_iptw)





### END ###