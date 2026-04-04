# create summary table...

# directory declaration 
here::i_am("R/04_summary_stats.R")

#libraries
library(tidyverse)
library(flextable)

# read in data

aus  <- readRDS(paste0(here::here(),"/data/working/aus_analysis_data.rds"))
can  <- readRDS(paste0(here::here(),"/data/working/can_analysis_data.rds"))
ire  <- readRDS(paste0(here::here(),"/data/working/ire_analysis_data.rds"))
gbr  <- readRDS(paste0(here::here(),"/data/working/uk_analysis_data.rds"))

aus <- aus|>ungroup()|>
  select(session,session_start,session_end,promoted_min,promoted_shad, promoted_front,
         speech_window_end,n_speeches,elite_school,elite_uni,term_length,
         staffer,Female, age_entry, promoted_first_term)
aus$country<-'Australia'

can <- can|>ungroup()|>
  select(session,session_start,session_end,promoted_min,
         speech_window_end,n_speeches, elite_school,elite_uni,term_length,
         staffer,Female, age_entry,promoted_first_term)
can$country<-'Canada'

ire<-ire |>ungroup()|>
  select(session,session_start,session_end,promoted_min, 
         speech_window_end,n_speeches,elite_school,elite_uni,term_length,
         Female, age_entry, promoted_first_term)
ire$country<-'Ireland'

gbr<-gbr |>ungroup()|>
  select(session,session_start,session_end,promoted_front,
         speech_window_end,n_speeches,elite_school,elite_uni,term_length,
         staffer,Female, age_entry,promoted_first_term)
gbr$country<-'United Kingdom'

# concatenating summary

flextable<-bind_rows(aus, can, ire, gbr)|>
  group_by(country)|>
  summarise(`Time Period`=paste0(range(c(lubridate::year(session_start),
                                lubridate::year(session_end))), collapse='-'),
            
            `Major Party MPs/TDs`=n(),
            
            `Promoted Minister`= paste0(mean(promoted_min, na.rm = T)|>round(2), " (",
                                        sd(promoted_min, na.rm = T)|>round(2), ")"),
            
            `Promoted Shadow`=paste0(mean(promoted_shad, na.rm = T)|>round(2), " (",
                                     sd(promoted_shad, na.rm = T)|>round(2), ")"),
            
            `Promoted Frontbench`=paste0(mean(promoted_front, na.rm = T)|>round(2), " (",
                                     sd(promoted_front, na.rm = T)|>round(2), ")"),
            
            `Promoted First Term` = paste0(mean(promoted_first_term, na.rm = T)|>round(2), " (",
                                           sd(promoted_first_term, na.rm = T)|>round(2), ")"),,
            `First Term Speeches`=paste0(mean(n_speeches, na.rm = T)|>round(2), " (",
                                    sd(n_speeches, na.rm = T)|>round(2), ")"),
            `First Term Speeches/Year`=paste0(mean(n_speeches/((term_length+1)/365), na.rm = T)|>round(2), " (",
                                         sd(n_speeches/((term_length+1)/365), na.rm = T)|>round(2), ")"),
            
            `Elite School`=paste0(mean(elite_school, na.rm = T)|>round(2), " (",
                                    sd(elite_school, na.rm = T)|>round(2), ")"),
            
            `Elite University`=paste0(mean(elite_uni, na.rm = T)|>round(2), " (",
                                        sd(elite_uni, na.rm = T)|>round(2), ")"),
            
            `Political Staffer` =paste0(mean(staffer, na.rm = T)|>round(2), " (",
                                        sd(staffer, na.rm = T)|>round(2), ")"),
            
            Female = paste0(mean(Female, na.rm = T)|>round(2), " (",
                           sd(Female, na.rm = T)|>round(2), ")"),
            `Age at Entry` = paste0(mean(age_entry, na.rm = T)|>round(2), " (",
                            sd(age_entry, na.rm = T)|>round(2), ")")
            
            
            
  )|> t()|>as_tibble(table,rownames='row_names')|>
  janitor::row_to_names(row_number = 1)|>
  mutate_all(~ ifelse(. == "NaN (NA)", "-", .))|>
  rename(` `='country')




saveRDS(flextable, paste0(here::here(),"/drafts/tables/summary_stats.rds"))
