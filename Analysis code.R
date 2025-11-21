library(tidyverse)
library(readxl)
library(brms)
library(survival)
library(survminer)

dt <- dataset %>%
  mutate(
    group = factor(group, levels=c("DDP","DSV","SS")),
    fatigue_cycles = fatigue_cycles,
    cens = is.na(ultimate_N) & fatigue_cycles >= 1000)

table(dt$group)
summary(dt[,c("width_mm","thick_mm","fatigue_cycles")])
surv_dat <- dt %>%
  transmute(
    time   = fatigue_cycles,
    status = ifelse(cens, 0, 1),
    group, width_mm, thick_mm
  ) %>% drop_na(time)
pri <- c(
  set_prior("normal(0,1)", class="b"),        
  set_prior("student_t(3,0,2.5)", class="shape")  
)
fit_surv <- brm(
  bf(time | cens(1 - status) ~ group + width_mm + thick_mm),
  data = surv_dat,
  family = weibull(),     
  prior = pri,
  chains = 4, iter = 4000, warmup = 1000, cores = 4,
  control = list(adapt_delta = 0.95, max_treedepth = 12),
  seed = 42
)

fit_surv
plot(fit_surv)        

post <- posterior::as_draws_df(fit_surv)
TR_DSV_vs_DDP <- exp(post$b_groupDSV)
TR_SS_vs_DDP  <- exp(post$b_groupSS)

P_DDP_better_vs_DSV <- mean(TR_DSV_vs_DDP < 1)
P_DDP_better_vs_SS  <- mean(TR_SS_vs_DDP  < 1)

P_DDP_better_vs_DSV 
P_DDP_better_vs_SS

library(dplyr)

summ <- brms::posterior_summary(fit_surv, variable = c("b_groupDSV","b_groupSS"))

out <- data.frame(
  contrast = c("DSV vs DDP","SS vs DDP"),
  TR  = exp(summ[,"Estimate"]),
  l95 = exp(summ[,"Q2.5"]),
  u95 = exp(summ[,"Q97.5"])
)

out %>%
  mutate(across(where(is.numeric), ~round(.x, 3)))

fit_km <- survfit(Surv(time, status) ~ group, data = surv_dat)
ggsurvplot(fit_km, risk.table = TRUE, conf.int = TRUE)

