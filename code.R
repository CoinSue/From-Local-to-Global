library("bruceR");
library(dplyr);
library(effsize);
library(psych);
library(lavaan);
set.wd()

data <- import("实验后问卷（n = 46）.xlsx")
data1 <- import("题目抽取_抽签助手.xlsx")
data <- left_join(data, data1, by = "姓名")


Freq(data$`3、您的性别：`)
Freq(data$`5、您的学历（截至当前）：`)
Describe(data$`4、您的年龄`)


colnames(data)[22:28] <- paste0("CCCS", 1:7)
data[, 37] <- NULL
colnames(data)[29:38] <- paste0("EduFlow", 1:10)
colnames(data)[39] <- "EduFlow12"
colnames(data)[9] <- "gender"
colnames(data)[10] <- "age"
colnames(data)[11] <- "edu"
colnames(data)[13:20] <- paste0("Covariates", 1:8)
colnames(data)[21] <- "cov4"
data <- data %>%
  mutate(
    cov2 = ifelse(
      Covariates4 == 1 | Covariates5 == 1 | Covariates6 == 1,
      1, 2
    )
  )

data[19,115] <- 1
#0 = nonAI, 1 = AI
data <- data %>%
  mutate(
    group = ifelse(group == 2, 1,
                   ifelse(group == 1, 0, NA_real_))
  )
data$group_f <- factor(
  data$group,
  levels = c(0, 1),
  labels = c("non-AI", "AI")
)


data <-  as.data.table(data)
data[, `:=`(
  cognitive_absorption = MEAN(data, vars = cc("EduFlow1, EduFlow5, EduFlow9")),
  time_transformation = MEAN(data, vars = cc("EduFlow2, EduFlow6, EduFlow10")),
  loss_of_self_consciousness = MEAN(data, vars = cc("EduFlow3, EduFlow7")),
  autotelic_experience = MEAN(data, vars = cc("EduFlow4, EduFlow8, EduFlow12")),
  
  flow = MEAN(data, varrange = "EduFlow1:EduFlow12"),
  
  CCCS = MEAN(data, varrange = "CCCS1:CCCS7"),
  relevance = MEAN(data, vars = cc("Exp1.TCCC1, Exp1.TCCC2, Exp1.TCCC3
                                   ,Exp2.TCCC1, Exp2.TCCC2, Exp2.TCCC3
                                   ,Exp3.TCCC1, Exp3.TCCC2, Exp3.TCCC3
                                   ,Exp4.TCCC1, Exp4.TCCC2, Exp4.TCCC3
                                   ,Exp5.TCCC1, Exp5.TCCC2, Exp5.TCCC3
                                   ")),
  novelty = MEAN(data, vars = cc("Exp1.TCCC4, Exp1.TCCC5, Exp1.TCCC6
                                   ,Exp2.TCCC4, Exp2.TCCC5, Exp2.TCCC6
                                   ,Exp3.TCCC4, Exp3.TCCC5, Exp3.TCCC6
                                   ,Exp4.TCCC4, Exp4.TCCC5, Exp4.TCCC6
                                   ,Exp5.TCCC4, Exp5.TCCC5, Exp5.TCCC6
                                   ")),
  elaboration = MEAN(data, vars = cc("Exp1.TCCC7, Exp1.TCCC8, Exp1.TCCC9
                                   ,Exp2.TCCC7, Exp2.TCCC8, Exp2.TCCC9
                                   ,Exp3.TCCC7, Exp3.TCCC8, Exp3.TCCC9
                                   ,Exp4.TCCC7, Exp4.TCCC8, Exp4.TCCC9
                                   ,Exp5.TCCC7, Exp5.TCCC8, Exp5.TCCC9
                                   ")),
  thoroughness = MEAN(data, vars = cc("Exp1.TCCC10, Exp1.TCCC11, Exp1.TCCC12
                                   ,Exp2.TCCC10, Exp2.TCCC11, Exp2.TCCC12
                                   ,Exp3.TCCC10, Exp3.TCCC11, Exp3.TCCC12
                                   ,Exp4.TCCC10, Exp4.TCCC11, Exp4.TCCC12
                                   ,Exp5.TCCC10, Exp5.TCCC11, Exp5.TCCC12
                                   ")),
  inclusiveness = MEAN(data, vars = cc("Exp1.TCCC13, Exp1.TCCC14, Exp1.TCCC15
                                   ,Exp2.TCCC13, Exp2.TCCC14, Exp2.TCCC15
                                   ,Exp3.TCCC13, Exp3.TCCC14, Exp3.TCCC15
                                   ,Exp4.TCCC13, Exp4.TCCC14, Exp4.TCCC15
                                   ,Exp5.TCCC13, Exp5.TCCC14, Exp5.TCCC15
                                   ")),
  task_CCC = MEAN(data, varrange="Exp4.TCCC1:Exp5.TCCC15"),
  cov1 = MEAN(data, varrange="Covariates1:Covariates3"),
  cov3 = MEAN(data, varrange="Covariates7:Covariates8")
)]
# 
# Alpha(data, varrange="CCCS1:CCCS7")
# Alpha(data, vars = cc("EduFlow1, EduFlow5, EduFlow9"))
# Alpha(data, vars = cc("EduFlow2, EduFlow6, EduFlow10"))
# Alpha(data, vars = cc("EduFlow3, EduFlow7"))
# Alpha(data, vars = cc("EduFlow4, EduFlow8, EduFlow12"))



# #relevance
# col_index_list <- list(
#   c(40,55,70,85,100),  # 第1题
#   c(41,56,71,86,101),  # 第2题
#   c(42,57,72,87,102)   # 第3题
# )
# icc3k_values <- sapply(col_index_list, function(index) {
#   icc_result <- ICC(x = data[, index])
#   icc_result[["results"]][["ICC"]][[6]]  # 提取ICC3k
# })
# mean(icc3k_values)
# #novelty
# col_index_list <- list(
#   c(43,58,73,88,103),  # 第1题
#   c(44,59,74,89,104),  # 第2题
#   c(45,60,75,90,105)   # 第3题
# )
# icc3k_values <- sapply(col_index_list, function(index) {
#   icc_result <- ICC(x = data[, index])
#   icc_result[["results"]][["ICC"]][[6]]  # 提取ICC3k
# })
# mean(icc3k_values)
# #elaboration
# col_index_list <- list(
#   c(46,61,76,91,106),  # 第1题
#   c(47,62,77,92,107),  # 第2题
#   c(48,63,78,93,108)   # 第3题
# )
# icc3k_values <- sapply(col_index_list, function(index) {
#   icc_result <- ICC(x = data[, index])
#   icc_result[["results"]][["ICC"]][[6]]  # 提取ICC3k
# })
# mean(icc3k_values)
# #thoroughness
# col_index_list <- list(
#   c(49,64,79,94,109),  # 第1题
#   c(50,65,80,95,110),  # 第2题
#   c(51,66,81,96,111)   # 第3题
# )
# icc3k_values <- sapply(col_index_list, function(index) {
#   icc_result <- ICC(x = data[, index])
#   icc_result[["results"]][["ICC"]][[6]]  # 提取ICC3k
# })
# mean(icc3k_values)
# #inclusiveness
# col_index_list <- list(
#   c(52,67,82,97,112),  # 第1题
#   c(53,68,83,98,113),  # 第2题
#   c(54,69,84,99,114)   # 第3题
# )
# icc3k_values <- sapply(col_index_list, function(index) {
#   icc_result <- ICC(x = data[, index])
#   icc_result[["results"]][["ICC"]][[6]]  # 提取ICC3k
# })
# mean(icc3k_values)


#################
# Corr(data[,c(118:128)], file = "1.docx")




###############################t test
car::leveneTest(task_CCC ~ group_f, data = data)
t.test(task_CCC ~ group_f, data = data, var.equal = TRUE)
cohen.d(task_CCC ~ group_f, data = data)

car::leveneTest(relevance ~ group_f, data = data)
t_test1 <- t.test(relevance ~ group_f, data = data, var.equal = TRUE)
cohen.d(relevance ~ group_f, data = data)

car::leveneTest(novelty ~ group_f, data = data)
t_test2 <- t.test(novelty ~ group_f, data = data, var.equal = TRUE)
cohen.d(novelty ~ group_f, data = data)

car::leveneTest(thoroughness ~ group_f, data = data)
t_test3 <- t.test(thoroughness ~ group_f, data = data, var.equal = TRUE)
cohen.d(thoroughness ~ group_f, data = data)

car::leveneTest(elaboration ~ group_f, data = data)
t_test4 <- t.test(elaboration ~ group_f, data = data, var.equal = TRUE)
cohen.d(elaboration ~ group_f, data = data)

car::leveneTest(inclusiveness ~ group_f, data = data)
t_test5 <- t.test(inclusiveness ~ group_f, data = data, var.equal = TRUE)
cohen.d(inclusiveness ~ group_f, data = data)

p_values <- c(
  t_test1$p.value,  
  t_test2$p.value,  
  t_test3$p.value,  
  t_test4$p.value,  
  t_test5$p.value   
)
p.adjust(p_values, method = "bonferroni")




library(tidyverse)


data_long <- data %>%
  select('序号', group_f, relevance, novelty, thoroughness, elaboration, inclusiveness) %>%
  pivot_longer(
    cols = c(relevance, novelty, thoroughness, elaboration, inclusiveness),
    names_to = "dimension",
    values_to = "score"
  )


data_long$dimension <- factor(
  data_long$dimension,
  levels = c("relevance", "novelty", "thoroughness", "elaboration", "inclusiveness"),
  labels = c("Relevance", "Novelty", "Thoroughness", "Elaboration", "Inclusiveness")
)

summary_df <- data_long %>%
  group_by(group_f, dimension) %>%
  summarise(
    mean = mean(score),
    sd = sd(score),
    n = n(),
    se = sd / sqrt(n),
    ci = qt(0.975, df = n - 1) * se,
    .groups = "drop"
  )


y_star <- max(summary_df$mean + summary_df$ci) + 0.15

sig_df <- summary_df %>%
  distinct(dimension) %>%   
  mutate(
    y_pos = y_star,
    label = "***"
  )



library(ggplot2)
png(filename = "Figure1.png",width = 1300,height = 848,units = "px",res = 200)
ggplot() +

  geom_col(
    data = summary_df,
    aes(x = dimension, y = mean, fill = group_f),
    position = position_dodge(width = 0.6),
    width = 0.55,
    alpha = 0.85
  ) +
  

  geom_errorbar(
    data = summary_df,
    aes(
      x = dimension,
      ymin = mean - ci,
      ymax = mean + ci,
      group = group_f
    ),
    position = position_dodge(width = 0.6),
    width = 0.15,
    linewidth = 0.9
  ) +
  

  geom_jitter(
    data = data_long,
    aes(x = dimension, y = score, color = group_f),
    position = position_jitterdodge(
      jitter.width = 0.12,
      dodge.width = 0.6
    ),
    alpha = 0.55,
    size = 2
  ) +
  
  geom_text(
    data = sig_df,
    aes(x = dimension, y = y_pos, label = label),
    inherit.aes = FALSE,
    size = 6,
    fontface = "bold"
  ) +


  scale_fill_manual(
    values = c("non-AI" = "#AFC2DC", "AI" = "#FDBFCA")
  ) +
  scale_color_manual(
    values = c("non-AI" = "#7F8FAE", "AI" = "#E88A9A")
  ) +
  
  labs(
    x = NULL,
    y = "Dimension Score",
    fill = "Group",
    color = "Group"
  ) +
  
  theme_classic(base_size = 14) +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 11),
    axis.text.x = element_text(size = 12),
    axis.title.y = element_text(size = 13)
  )
dev.off()





##########################measurement model
# cfa_model <- '
#   CCCtask =~ relevance + novelty + elaboration + thoroughness + inclusiveness
# '
# fit_cfa <- cfa(
#   model     = cfa_model,
#   data      = data,
#   estimator = "MLR"
# )
# summary(
#   fit_cfa,
#   fit.measures = TRUE,
#   standardized = TRUE
# )




#latent moderation: task_trait(1) x task_CCC(1)
# data <- data %>%
#   mutate(
#     CCCS_c = as.numeric(scale(CCCS, center = TRUE, scale = FALSE)),
#     int_gc = group * CCCS_c
#   )
# SD_CCCS_c <- sd(data$CCCS_c, na.rm = TRUE)
# 
# model_lm <- '
#   CCCtask =~ relevance + novelty + elaboration + thoroughness + inclusiveness
#   CCCtask ~ b1*group + b2*CCCS_c + b3*int_gc
# '
# 
# fit_lm <- sem(
#   model     = model_lm,
#   data      = data,
#   estimator = "MLR"
# )
# 
# summary(fit_lm, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# #dimensional moderation: task_trait(1) x task_CCC(5)
# fit <- lm(data = data, relevance ~ group + CCCS_c + int_gc)
# summary(fit)
# fit <- lm(data = data, novelty ~ group + CCCS_c + int_gc)
# summary(fit)
# fit <- lm(data = data, elaboration ~ group + CCCS_c + int_gc)
# summary(fit)
# fit <- lm(data = data, thoroughness ~ group + CCCS_c + int_gc)
# summary(fit)
# fit <- lm(data = data, inclusiveness ~ group + CCCS_c + int_gc)
# summary(fit)


#category moderation: task_trait(1) x task_CCC(5)

library(effectsize)

med <- median(data$CCCS, na.rm = TRUE)
data <- data %>%
  mutate(
    CCCS_group = ifelse(CCCS >= med, "High", "Low"),
    CCCS_group = factor(CCCS_group, levels = c("Low", "High"))
  )
table(data$CCCS_group)


# aov_fit <- aov(task_CCC ~ group_f * CCCS_group,data = data)
# summary(aov_fit)
aov_fit <- aov(relevance ~ group_f * CCCS_group,data = data)
eta_squared(aov_fit, partial = TRUE)
summary(aov_fit)
aov_fit <- aov(novelty ~ group_f * CCCS_group,data = data)
eta_squared(aov_fit, partial = TRUE)
summary(aov_fit)
aov_fit <- aov(elaboration ~ group_f * CCCS_group,data = data)
eta_squared(aov_fit, partial = TRUE)
summary(aov_fit)
aov_fit <- aov(thoroughness ~ group_f * CCCS_group,data = data)
eta_squared(aov_fit, partial = TRUE)
summary(aov_fit)
aov_fit <- aov(inclusiveness ~ group_f * CCCS_group + cov3 + cov2 + cov4 + gender
                 ,data = data)
eta_squared(aov_fit, partial = TRUE)
summary(aov_fit)#significant


library(emmeans)
emm <- emmeans(
  aov_fit,
  ~ group_f * CCCS_group
)
emm


library(ggplot2)
emm_df <- as.data.frame(emm)

png(filename = "Figure2.png",width = 1300,height = 848,units = "px",res = 200)
ggplot(emm_df,
       aes(x = group_f,
           y = emmean,
           group = CCCS_group,
           color = CCCS_group)) +
  geom_point(position = position_dodge(0.2), size = 3) +
  geom_line(position = position_dodge(0.2), linewidth = 1.3) +
  geom_errorbar(
    aes(ymin = emmean - SE, ymax = emmean + SE),
    width = 0.1,
    position = position_dodge(0.2)
  ) +
  labs(
    x = "Experimental Group",
    y = "Inclusiveness (Adjusted Mean)",
    color = "Trait Cross-Cultural Creativity"
  ) +
  scale_color_manual(
    values = c("Low" = "#AFC2DC", "High" = "#FDBFCA")
  ) +
  theme_classic(base_size = 14)+
  theme(
    legend.title = element_text(size = 12)
  )
dev.off()
# simple effect of group within each CCCS level
simple_group <- emmeans(aov_fit, ~ group_f | CCCS_group)
pairs(simple_group)





#latent mediation: flow(4) x task_CCC(1)
# library(lavaan)
# 
# flow_vars <- c(
#   "cognitive_absorption",
#   "time_transformation",
#   "loss_of_self_consciousness",
#   "autotelic_experience"
# )
# 
# fit_one_mediation <- function(med_var, dat){
#   
#   model <- paste0('
#     # latent outcome (task-level CCC)
#     CCCtask =~ relevance + novelty + elaboration + thoroughness + inclusiveness
# 
#     # mediation paths
#     ', med_var, ' ~ a*group
#     CCCtask ~ b*', med_var, ' + cprime*group
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   ')
#   
#   sem(
#     model     = model,
#     data      = dat,
#     estimator = "MLR",
#     se        = "bootstrap",
#     bootstrap = 2000,
#     missing   = "FIML"
#   )
# }
# 
# # 1) 拟合四个模型
# fits <- setNames(lapply(flow_vars, fit_one_mediation, dat = data), flow_vars)
# 
# # 2) 抽取间接效应 ind 的估计、bootstrap CI、p 值
# get_indirect <- function(fit, med_name){
#   pe <- parameterEstimates(fit, ci = TRUE, level = 0.95)
#   row <- pe[pe$label == "ind", , drop = FALSE]
#   data.frame(
#     mediator = med_name,
#     est      = row$est,
#     se       = row$se,
#     z        = row$z,
#     p        = row$pvalue,
#     ci.lower = row$ci.lower,
#     ci.upper = row$ci.upper
#   )
# }
# 
# ind_table <- do.call(rbind, Map(get_indirect, fits, names(fits)))
# 
# 
# ind_table$p_BH <- p.adjust(ind_table$p, method = "BH")
# 
# ind_table





#dimensional mediation: flow(4) x task_CCC(5)
# model <- '
#     cognitive_absorption ~ a*group
#     task_CCC ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     task_CCC ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     task_CCC ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     task_CCC ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# 
# 
# 
# 
# model <- '
#     cognitive_absorption ~ a*group
#     relevance ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     relevance ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     relevance ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     relevance ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# 
# 
# 
# 
# model <- '
#     cognitive_absorption ~ a*group
#     novelty ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     novelty ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     novelty ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     novelty ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# 
# 
# 
# 
# model <- '
#     cognitive_absorption ~ a*group
#     elaboration ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     elaboration ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     elaboration ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     elaboration ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# 
# model <- '
#     cognitive_absorption ~ a*group
#     thoroughness ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     thoroughness ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     thoroughness ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     thoroughness ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# model <- '
#     cognitive_absorption ~ a*group
#     inclusiveness ~ b*cognitive_absorption + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     time_transformation ~ a*group
#     inclusiveness ~ b*time_transformation + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     loss_of_self_consciousness ~ a*group
#     inclusiveness ~ b*loss_of_self_consciousness + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# model <- '
#     autotelic_experience ~ a*group
#     inclusiveness ~ b*autotelic_experience + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)



# #dimensional mediation: flow(1) x task_CCC(5)
# model <- '
#     flow ~ a*group
#     relevance ~ b*flow + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# model <- '
#     flow ~ a*group
#     novelty ~ b*flow + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# model <- '
#     flow ~ a*group
#     elaboration ~ b*flow + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# model <- '
#     flow ~ a*group
#     thoroughness ~ b*flow + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
# 
# 
# 
# 
# model <- '
#     flow ~ a*group
#     inclusiveness ~ b*flow + cprime*group 
# 
#     # effects
#     ind := a*b
#     total := cprime + (a*b)
#   '
# fit <- sem(model = model,data = data,estimator = "ML",se = "bootstrap", bootstrap = 1000)
# summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)





# #dimensional moderation: flow(4) x group(1) x taskCCC (5)
# 
# #total
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, task_CCC ~ group + flow_c + int_gc)
# summary(fit)
# 
# 
# #relevance
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, relevance ~ group + flow_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
#     int_gc = group * cognitive_absorption_c
#   )
# fit <- lm(data = data, relevance ~ group + cognitive_absorption_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
#     int_gc = group * time_transformation_c
#   )
# fit <- lm(data = data, relevance ~ group + time_transformation_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
#     int_gc = group * loss_of_self_consciousness_c
#   )
# fit <- lm(data = data, relevance ~ group + loss_of_self_consciousness_c + int_gc
#           + cov1 + cov3 + cov4 + gender)
# summary(fit)#差点！！！！！！！
# 
# data <- data %>%
#   mutate(
#     autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE)),
#     int_gc = group * autotelic_experience_c
#   )
# fit <- lm(data = data, relevance ~ group + autotelic_experience_c + int_gc)
# summary(fit)
# 
# 
# 
# 
# #novelty
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, novelty ~ group + flow_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
#     int_gc = group * cognitive_absorption_c
#   )
# fit <- lm(data = data, novelty ~ group + cognitive_absorption_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
#     int_gc = group * time_transformation_c
#   )
# fit <- lm(data = data, novelty ~ group + time_transformation_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
#     int_gc = group * loss_of_self_consciousness_c
#   )
# fit <- lm(data = data, novelty ~ group + loss_of_self_consciousness_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE)),
#     int_gc = group * autotelic_experience_c
#   )
# fit <- lm(data = data, novelty ~ group + autotelic_experience_c + int_gc)
# summary(fit)
# 
# 
# 
# 
# #elaboration
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, elaboration ~ group + flow_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
#     int_gc = group * cognitive_absorption_c
#   )
# fit <- lm(data = data, elaboration ~ group + cognitive_absorption_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
#     int_gc = group * time_transformation_c
#   )
# fit <- lm(data = data, elaboration ~ group + time_transformation_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
#     int_gc = group * loss_of_self_consciousness_c
#   )
# fit <- lm(data = data, elaboration ~ group + loss_of_self_consciousness_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE)),
#     int_gc = group * autotelic_experience_c
#   )
# fit <- lm(data = data, elaboration ~ group + autotelic_experience_c + int_gc
#           + cov1 + cov3 + cov4 + gender)
# summary(fit)#差点！！！！！！！
# 
# 
# 
# 
# 
# #thoroughness
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, thoroughness ~ group + flow_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
#     int_gc = group * cognitive_absorption_c
#   )
# fit <- lm(data = data, thoroughness ~ group + cognitive_absorption_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
#     int_gc = group * time_transformation_c
#   )
# fit <- lm(data = data, thoroughness ~ group + time_transformation_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
#     int_gc = group * loss_of_self_consciousness_c
#   )
# fit <- lm(data = data, thoroughness ~ group + loss_of_self_consciousness_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE)),
#     int_gc = group * autotelic_experience_c
#   )
# fit <- lm(data = data, thoroughness ~ group + autotelic_experience_c + int_gc)
# summary(fit)
# 
# 
# 
# 
# 
# #inclusiveness
# data <- data %>%
#   mutate(
#     flow_c = as.numeric(scale(flow, center = TRUE, scale = FALSE)),
#     int_gc = group * flow_c
#   )
# fit <- lm(data = data, inclusiveness ~ group + flow_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
#     int_gc = group * cognitive_absorption_c
#   )
# fit <- lm(data = data, inclusiveness ~ group + cognitive_absorption_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
#     int_gc = group * time_transformation_c
#   )
# fit <- lm(data = data, inclusiveness ~ group + time_transformation_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
#     int_gc = group * loss_of_self_consciousness_c
#   )
# fit <- lm(data = data, inclusiveness ~ group + loss_of_self_consciousness_c + int_gc)
# summary(fit)
# 
# data <- data %>%
#   mutate(
#     autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE)),
#     int_gc = group * autotelic_experience_c
#   )
# fit <- lm(data = data, inclusiveness ~ group + autotelic_experience_c + int_gc)
# summary(fit)





#flow
data <- data %>%
  mutate(
    cognitive_absorption_c = as.numeric(scale(cognitive_absorption, center = TRUE, scale = FALSE)),
    int_gc = group * cognitive_absorption_c
  )
fit <- lm(data = data, task_CCC ~ group + cognitive_absorption_c + int_gc
          )
summary(fit)

data <- data %>%
  mutate(
    time_transformation_c = as.numeric(scale(time_transformation, center = TRUE, scale = FALSE)),
    int_gc = group * time_transformation_c
  )
fit <- lm(data = data, task_CCC ~ group + time_transformation_c + int_gc
          )
summary(fit)

data <- data %>%
  mutate(
    loss_of_self_consciousness_c = as.numeric(scale(loss_of_self_consciousness, center = TRUE, scale = FALSE)),
    int_gc = group * loss_of_self_consciousness_c
  )
fit <- lm(data = data, task_CCC ~ group + loss_of_self_consciousness_c + int_gc
          + cov1 + cov3 + cov4 + gender)
summary(fit)

data <- data %>%
  mutate(
    autotelic_experience_c = as.numeric(scale(autotelic_experience, center = TRUE, scale = FALSE))
  )
fit <- lm(data = data, task_CCC ~ group_f * autotelic_experience_c
          + gender + cov3)
summary(fit)#significant


library(emmeans)

# 计算每个 group 下 autotelic_experience 的斜率
slopes <- emtrends(
  fit,
  ~ group_f,
  var = "autotelic_experience_c"
)

summary(slopes)



library(ggplot2)
png(filename = "Figure3.png",width = 1200,height = 848,units = "px",res = 200)
ggplot(data,
       aes(x = autotelic_experience_c,
           y = task_CCC,
           color = group_f)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    linewidth = 1.3
  ) +
  scale_color_manual(                 
    values = c(
      "AI" = "#E88A9A",
      "non-AI" = "#7F8FAE"
    )
  ) +
  labs(
    x = "Autotelic Experience (Centered)",
    y = "Task-level Cross-Cultural Creativity",
    color = "Experimental Group"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.title = element_text(size = 11)
  )
dev.off()