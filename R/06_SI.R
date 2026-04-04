# additional analysis to be passed to the SI document 

# Setup ####
rm(list = ls())

# set.seed

set.seed(999)

here::i_am("R/06_SI.R")

# load in environment

load(paste0(here::here(),"/drafts/tables/analysis.rds"))

# packages

library(survival) 
library(tidyverse)
library(ggplot2)
library(nnet)
library(broom)
library(knitr)
library(kableExtra)
library(gtsummary)
library(ggeffects)
library(marginaleffects)
library(ausPH)
library(mice)
library(miceadds)
library(mitools)
library(nnet)
library(sjPlot)
library(modelsummary)
library(metafor)
library(sandwich)
library(parallel)
library(flextable)


# Model sets ####

aus<-aus|>mutate( 
  n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
  log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))

can<-can|>mutate( 
  n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
  log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))

ire<-ire|>mutate( 
  n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
  log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))

gbr<-gbr|>mutate( 
  n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
  log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))

# Logit models with listwise deletion ####

log_aus_simple<- glm(promoted_min~log_n_speeches_per_year+Female+age_entry+
                log(term_length+1)+session+party,
              data=aus)

log_aus_full<- glm(promoted_min~log_n_speeches_per_year +staffer+
                elite_uni+elite_school+Female+age_entry+
                log(term_length+1)+session+party,
              data=aus)

log_can_simple<- glm(promoted_min~log_n_speeches_per_year+
                     Female+age_entry+
                    log(term_length+1)+session+party,
                   data=can)


log_can_full<- glm(promoted_min~log_n_speeches_per_year +staffer+
                elite_uni+elite_school+Female+age_entry+
                log(term_length+1)+session+party,
              data=can)

log_ire_simple<- glm(promoted_min~log_n_speeches_per_year +
               Female+age_entry+
                log(term_length+1)+session+party,
              data=ire)

log_ire_full<- glm(promoted_min~log_n_speeches_per_year +
                       elite_uni+elite_school+Female+age_entry+
                       log(term_length+1)+session+party,
                     data=ire)


log_gbr_simple<- glm(promoted_front~log_n_speeches_per_year +
                       Female+age_entry+
                      log(term_length+1) +session+party,
                   data=gbr)

summary(log_gbr_simple)

log_gbr_full<- glm(promoted_front~log_n_speeches_per_year +staffer+
                elite_uni+elite_school+Female+age_entry+
                log(term_length+1)+session+party,
              data=gbr)


log_models <- list(
  log_aus_simple,
   log_aus_full,
 log_can_simple,
  log_can_full,
  log_ire_simple,
   log_ire_full,
   log_gbr_simple,
    log_gbr_full
)

custom_row_log <- tibble::tibble(
  term = "Party/Term Fixed Effects Included",
  log_aus_simple = "Yes",
  log_aus_full = "Yes", 
  log_can_simple = "Yes",
  log_can_full = "Yes", 
  log_ire_simple = "Yes",
  log_ire_full = "Yes",
  log_gbr_simple = "Yes",
  log_gbr_full = "Yes"
)
attr(custom_row_log, 'position') <- c(18, 1)









## save out 


save.image("drafts/tables/SI.rds")
