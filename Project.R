library(bayestestR)
library(bayesplot)
library(tidyverse)
placekick <- read.csv("Placekick.csv")
head(placekick,20)
install.packages("cmdstanr", repos = c('https://stan-dev.r-universe.dev', getOption("repos")))
library(cmdstanr)
install_cmdstan(overwrite = TRUE)
set_cmdstan_path(path = NULL)
library(brms)
options(brms.backend= "cmdstanr")
#Weakly Informative

normal_prior_pred <- c(set_prior("normal(0,.5)",class = "Intercept"),
                       set_prior("normal(0,.5)",class = "b",coef = "change"),
                       set_prior("normal(0,.5)",class = "b",coef = "wind"),
                       set_prior("normal(0,.5)",class = "b",coef = "distance"),
                       set_prior("normal(0,.5)",class = "b",coef ="field"))
normal_prior <- brm(good ~ distance+change+field+wind,data = placekick, 
                  family = bernoulli(link = "logit"),prior = normal_prior_pred)
prior_check <- brm(good ~ distance+change+field+wind,data = placekick, 
                    family = bernoulli(link = "logit"),prior = normal_prior_pred,sample_prior = "only")
pp_check(prior_check,type ="bars",ndraws = 100)
qlogis(.88)
plogis((qlogis(.88)+c(-2*.5,0,2*.5)))
describe_posterior(strong_info_mod, exponentiate = TRUE,centrality = "mean")
summary(normal_prior)                  
yrep_normal_int <- posterior_predict(normal_prior)
ppc_bars(placekick$good,yrep = yrep_normal_int,freq = FALSE)+ 
  scale_x_continuous(breaks = c(0, 1), labels = c("Miss", "Success"))
describe_posterior(normal_prior, exponentiate = TRUE,centrality = "mean")
freq_fit<- glm(good ~ distance+change+field+wind, data = placekick, family="binomial")
summary(freq_fit)
new_kick <- data.frame(distance = 20 ,change =0,field =1, wind = 1)
pred<- posterior_epred(normal_prior,newdata = new_kick)
mean(pred)
kick_base <- data.frame(
  distance = 20,
  change   = 0,
  field    = 1,
  wind     = 0
)

kick_plus10 <- data.frame(
  distance = 30,
  change   = 0,
  field    = 1,
  wind     = 0
)
pred_base   <- posterior_epred(normal_prior, newdata = kick_base)
pred_plus10 <- posterior_epred(normal_prior, newdata = kick_plus10)
diff <- pred_plus10 - pred_base
mean(diff)
quantile(diff, c(0.025, 0.975))
draws <- as_draws_df(normal_prior)
or_10yd<- exp(10*draws$b_distance)
mean(or_10yd)
summary(freq_fit)
exp(10*-.1134)
#Strongly Informative
strongly_informative_prior <- c(
  set_prior("normal(2, 1)",    class = "Intercept"),
  set_prior("normal(-0.1, 0.1)", class = "b", coef = "distance"),
  set_prior("normal(-2, 0.1)",   class = "b", coef = "wind"),
  set_prior("normal(0.5, 0.1)",  class = "b", coef = "field"),
  set_prior("normal(0, 0.1)",    class = "b", coef = "change")
)
strong_info_mod <- brm(good ~ distance +wind +field +change, data = placekick, family =bernoulli(),
                       prior = strongly_informative_prior) 
summary(strong_info_mod)
yrep_strong <- posterior_predict(strong_info_mod)
ppc_bars(placekick$good,yrep = yrep_strong,freq = FALSE)+ 
  scale_x_continuous(breaks = c(0, 1), labels = c("Miss", "Success"))
describe_posterior(strong_info_mod, exponentiate = TRUE,centrality = "mean")
pred_base   <- posterior_epred(strong_info_mod, newdata = kick_base)
pred_plus10 <- posterior_epred(strong_info_mod, newdata = kick_plus10)
diff <- pred_plus10 - pred_base
mean(diff)
quantile(diff, c(0.025, 0.975))
draws_strong_info <- as_draws_df(strongly_informative_prior)
or_10yd_strong_info<- exp(10*draws$b_distance)
mean(or_10yd_strong_info)
exp(10*-.1134)

summary(freq_fit)
predict(freq_fit, newdata = kick_base, type = "response")
length(placekick$good[placekick$good==1])/length(placekick$good)
pp_check(strong_info_mod,"bars")
prop.table(table(placekick$good))
post_prob <- posterior_epred(strong_info_mod)
colMeans(post_prob)
pp_check(strong_info_mod,"bars",ndraws = 100)
loo_compare(normal_prior,strong_info_mod)
normal_prior <- add_criterion(normal_prior,"loo")
strong_info_mod<- add_criterion(normal_prior,"loo")
loo_compare(normal_prior,strong_info_mod)
summary(normal_prior)
summary(strong_info_mod)
waic(normal_prior)
waic(strong_info_mod)
summary(freq_fit)
        