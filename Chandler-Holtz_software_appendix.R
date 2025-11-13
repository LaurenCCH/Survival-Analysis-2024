library(survivoR)
library(naniar)
library(tidyverse)
library(survival)
library(survminer)
library(ggmosaic)
library(kableExtra)
library(tab)

castaways_first <- castaways %>%
  group_by(castaway_id) %>%
  slice_min(order_by = season, with_ties = TRUE) %>%
  slice_min(order_by = episode, with_ties = TRUE) %>%
  filter(version == "US", season < 40, season !=2)

castaway_ep_cut <- castaways_first %>%
  select(castaway_id, episode)

confessionals_0 <- confessionals %>%
  filter(version == "US", season < 40, season != 2) %>%
  group_by(castaway_id) %>%
  slice_min(order_by = season, with_ties = TRUE) %>%
  ungroup() %>%
  rename(episode_count = episode)

conf_1 <- merge(confessionals_0, castaway_ep_cut, sort = FALSE) %>%
  filter(episode_count <= episode) %>%
  group_by(castaway_id) %>%
  summarise(total_conf = sum(confessional_count), episode = max(episode)) %>%
  mutate(avg_conf_per_ep = total_conf / episode)

cast_conf <- inner_join(conf_1, castaways_first, by = c("castaway_id"))

cast_dat <- inner_join(cast_conf, castaway_details, by = "castaway_id")




vote <- "voted"
cast_dat$event <- ifelse(grepl(vote, cast_dat$result), 1, 0)



#____________________________________________________________

surv_Surv = Surv(cast_dat$day, cast_dat$event)

surv_fit = survfit(surv_Surv ~ 1, data = cast_dat, conf.type = "log-log")

# Get the restricted mean survival
print(surv_fit, print.rmean = TRUE)

surv_fit %>%
  ggsurvplot(conf.int = TRUE, risk.table = FALSE) +
  labs(x = "Time (in Days)")

###########________Gender__________
c1 <- c("#E97132", "#0F9ED5")

plot_dat_gen <- as.data.frame(table(cast_dat$gender))

ggplot(plot_dat_gen, aes(x = Var1, fill = Var1, y = Freq)) +
  geom_bar(fill = c1, stat = "identity") +
  geom_text(aes(label = Freq), vjust = -.5) +
  xlab("Gender") +
  ylab("Count") +
  ylim(0, 320) +
  theme_minimal()

cast_dat %>%
  group_by(gender) %>%
  summarise(n = n()) %>%
  mutate(prop = n / sum(n))

ggplot(cast_dat) + 
  geom_mosaic(aes(x = product(event), fill = gender)) +
  scale_fill_manual(values = c("#196B24", "#0F9ED5")) +
  xlab("Event") +
  ylab("Gender") +
  labs(fill = "Gender") +
  theme_mosaic()

# Get the Kaplan-Meier estimator
surv_fit_gen = survfit(surv_Surv ~ gender, data = cast_dat, conf.type = "log-log")

# Get the restricted mean survival
print(surv_fit_gen, print.rmean = TRUE)

surv_fit_gen %>%
  ggsurvplot(conf.int = FALSE, risk.table = FALSE, palette = c("#E97132", "#0F9ED5")) +
  labs(x = "Time (in Days)")

plot(surv_fit_gen)

surv_fit_gen %>%
  ggsurvplot(conf.int = TRUE, risk.table = FALSE, palette = c("#E97132", "#0F9ED5")) +
  labs(x = "Time (in Days)")

plot(surv_fit_gen)

survdiff_gen <- survdiff(Surv(cast_dat$day, cast_dat$event) ~ gender, data = cast_dat)

summary_table <- data.frame(
  #Group = names(survdiff_gen$n),  # Group names
  Var = survdiff_gen$n,             # Number of subjects in each group
  Observed = survdiff_gen$obs,         # Observed events in each group
  Expected = survdiff_gen$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 1.1 on 1 degrees of freedom, p = .3", general_title = "Test", symbol = c(""), title_format = "bold")

surv_gen_half = summary(surv_fit_gen, times = c(19), data.frame = TRUE)[, c("time", "surv", "strata", "lower", "upper")]
surv_gen_half

# Plot the median survival and confidence interval for each genre

gen_half_dat <- as.data.frame(surv_gen_half)

ggplot(gen_half_dat) +
  geom_pointrange(aes(ymin = lower, ymax = upper, color = strata, x = strata, y = surv)) +
  xlab("Gender") +
  ylab("Survival Probability") +
  labs(color = "Gender") +
  scale_x_discrete(labels = c("Female", "Male")) + 
  guides(color = "none") +
  theme_minimal()

#_____________________________________________________________________

cast_dat_pre_merge <- cast_dat %>%
  filter(day < 25)

surv_fit_gen_pre = survfit(Surv(cast_dat_pre_merge$day, cast_dat_pre_merge$event) ~ gender, data = cast_dat_pre_merge, conf.type = "log-log")

surv_fit_gen_pre %>%
  ggsurvplot(conf.int = TRUE, risk.table = FALSE, palette = c("#E97132", "#0F9ED5")) +
  labs(x = "Time (in Days)")

plot(surv_fit_gen_pre)

survdiff_gen_pre <- survdiff(Surv(cast_dat_pre_merge$day, cast_dat_pre_merge$event) ~ gender, data = cast_dat_pre_merge)

summary_table <- data.frame(
  #Group = names(survdiff_gen_pre$n),  # Group names
  Var = survdiff_gen_pre$n,             # Number of subjects in each group
  Observed = survdiff_gen_pre$obs,         # Observed events in each group
  Expected = survdiff_gen_pre$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 10.9 on 1 degrees of freedom, p = .001", general_title = "Test", symbol = c(""), title_format = "bold")

#____________________________________________________________

cast_dat_age <- cast_dat %>%
  mutate(age_bin = cut(age, breaks = c(0, 30, 40, 50, 100), labels = c("<30", "30-39", "40-49", "50+"), right = FALSE))

surv_fit_age = survfit(surv_Surv ~ age_bin, data = cast_dat_age, conf.type = "log-log")
survdiff_age <- survdiff(Surv(cast_dat_age$day, cast_dat_age$event) ~ age_bin, data = cast_dat_age)

summary_table <- data.frame(
  #Group = names(survdiff_gen_pre$n),  # Group names
  Var = survdiff_age$n,             # Number of subjects in each group
  Observed = survdiff_age$obs,         # Observed events in each group
  Expected = survdiff_age$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 1.5 on 3 degrees of freedom, p = .7", general_title = "Test", symbol = c(""), title_format = "bold")

summary_table <- data.frame(
  #Group = names(survdiff_gen_pre$n),  # Group names
  Var = survdiff_gen_pre$n,             # Number of subjects in each group
  Observed = survdiff_gen_pre$obs,         # Observed events in each group
  Expected = survdiff_gen_pre$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 10.9 on 1 degrees of freedom, p = .001", general_title = "Test", symbol = c(""), title_format = "bold")
# # 
# surv_age_half = summary(surv_fit_age, times = c(25), data.frame = TRUE)[, c("time", "surv", "strata", "lower", "upper")]
# surv_age_half

#________________________________________________________________

cast_dat_age_pre <- cast_dat_age %>%
  filter(day < 25)


surv_fit_age_pre = survfit(Surv(cast_dat_age_pre$day, cast_dat_age_pre$event) ~ age_bin, data = cast_dat_age_pre)

c3 <- c("#0F9eD5", "#A02B93", "#196B24", "#E97132")

surv_fit_age_pre %>%
  ggsurvplot(risk.table = FALSE, palette = c3, legend.labs = c("age = < 30", "age = 30-39", "age = 40-49", "age = 50+")) +
  #xlim(0, 35)
  labs(x = "Time (in Days)")

surv_fit_age_pre %>%
  ggsurvplot(risk.table = FALSE, palette = c3, conf.int = TRUE, legend.labs = c("age = < 30", "age = 30-39", "age = 40-49", "age = 50+")) +
  #xlim(0, 35)
  labs(x = "Time (in Days)")

survdiff_age_pre <- survdiff(Surv(cast_dat_age_pre$day, cast_dat_age_pre$event) ~ age_bin, data = cast_dat_age_pre)

summary_table <- data.frame(
  #Group = names(survdiff_age_pre$n),  # Group names
  Var = survdiff_age_pre$n,             # Number of subjects in each group
  Observed = survdiff_age_pre$obs,         # Observed events in each group
  Expected = survdiff_age_pre$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 12.9 on 3 degrees of freedom, p = .005", general_title = "Test", symbol = c(""), title_format = "bold")

surv_fit_age %>%
  ggsurvplot(risk.table = FALSE, conf.int = TRUE, palette = c3) +
  labs(x = "Time (in Days)")

#___________________________________________________________
# 
# surv1day = summary(surv_fit_age, times = c(25), data.frame = TRUE)[, c("time", "surv", "strata")]
# surv1day

#____________________________________________________________
mean(cast_dat$avg_conf_per_ep)
median(cast_dat$avg_conf_per_ep)
sd(cast_dat$avg_conf_per_ep)

ggplot(cast_dat) +
  geom_density(aes(x = avg_conf_per_ep), fill = "#4EA72E", alpha = .5) +
  xlab("Average Confessionals per Episode") +
  ylab("Density") +
  #geom_vline(xintercept = 2.5)+
  annotate("text", x = 9, y = .275, label= "Mean = 2.75", size = 5) +
  annotate("text", x = 9, y = .24, label= "Median = 2.5", size = 5) +
  annotate("text", x = 9, y = .205, label= "SD = 1.5", size = 5) +
  theme_minimal()

#_______________________________________________________________

fit = coxph(formula = Surv(time = day, event = event) ~ avg_conf_per_ep, 
            data = cast_dat)

fit %>% 
  summary() %>%
  kable(format = "html", digits = 3) %>%
  kable_styling()

confint(fit, level = .95, conf.type = "log-log")
confint(fit, level = .90, conf.type = "log-log")

cox.zph(fit)
plot(cox.zph(fit))
title(main = "P-value = 1.1e-07")

cox.zph(fit) %>%
  kable(format = "html", digits = 3) %>%
  kable_styling()
#Oops, the proportional hazards assumption is very violated

cast_dat_ph <- cast_dat %>%
  mutate(avg_conf_bin = cut(avg_conf_per_ep, breaks = c(0,2,4,20), labels = c("<2", "2-4", "4+")))

surv_fit = survfit(surv_Surv ~ avg_conf_bin, data = cast_dat_ph, conf.type = "log-log")

surv_summary(surv_fit) %>%
  mutate(log_surv = log(-log(surv))) %>%
  ggplot(aes(x = time, y = log_surv, group = avg_conf_bin, color = avg_conf_bin)) +
  geom_line(color = c4) + 
  xlab("Time (in Days)") +
  ylab("Log Survival") +
  labs(color = "Average\nConfessionals\nper Episode") +
  theme_minimal()

c4 <- c("#4EA72E", "#E97132", "#0F9eD5")

surv_fit %>%
  ggsurvplot(conf.int = TRUE, risk.table = FALSE, palette = c4) +
  labs(x = "Time (in Days)")

surv_fit %>%
  ggsurvplot(risk.table = FALSE, palette = c4) +
  labs(x = "Time (in Days)")

survdiff(Surv(cast_dat_ph$day, cast_dat_ph$event) ~ avg_conf_bin, data = cast_dat_ph)

survdiff_conf <- survdiff(Surv(cast_dat_ph$day, cast_dat_ph$event) ~ avg_conf_bin, data = cast_dat_ph)

summary_table <- data.frame(
  #Group = names(survdiff_conf$n),  # Group names
  Var = survdiff_conf$n,             # Number of subjects in each group
  Observed = survdiff_conf$obs,         # Observed events in each group
  Expected = survdiff_conf$exp    # p-value
)

summary_table %>%
  kable(format = "html", digits = 3) %>%
  kable_styling() %>%
  footnote("Chisq = 12.7 on 2 degrees of freedom, p = .002", general_title = "Test", symbol = c(""), title_format = "bold")

tabcoxph(fit, columns = c("beta.ci", "se", "hr.ci", "p"), decimals = 4)

# Hazard of being voted out is decreases by a multiplicative factor of .9374 for each increase of one in average confessionals per episode

mean(cast_dat$age)
median(cast_dat$age)
sd(cast_dat$age)

ggplot(cast_dat) +
  geom_density(aes(x = age), alpha = .5, fill = "#A02B93") +
  annotate("text", x = 45, y = .05, label= "Mean = 32.8", size = 5) +
  annotate("text", x = 45, y = .045, label= "Median = 29", size = 5) +
  annotate("text", x = 45, y = .04, label= "SD = 10.2", size = 5) +
  xlab("Age") +
  ylab("Density") +
  theme_minimal()

plot_dat_age<- as.data.frame(table(cast_dat_age$age_bin))

c3 <- c("#0F9eD5", "#A02B93", "#196B24", "#E97132")

ggplot(plot_dat_age, aes(x = Var1, fill = Var1, y = Freq)) +
  geom_bar(stat = "identity", fill = c3) +
  geom_text(aes(label = Freq), vjust = -.5) +
  xlab("Age") +
  ylab("Count") +
  ylim(0, 320) +
  theme_minimal()

c4 <- c("#0F9eD5", "#A02B93", "#196B24")

plot_dat_conf <- as.data.frame(table(cast_dat_ph$avg_conf_bin))

ggplot(plot_dat_conf, aes(x = Var1, fill = Var1, y = Freq)) +
  geom_bar(stat = "identity", fill = c4) +
  geom_text(aes(label = Freq), vjust = -.5) +
  xlab("Average # of Confessionals per Episode") +
  ylab("Count") +
  ylim(0, 300) +
  theme_minimal()