# Pre parliamentary characteristics

here::i_am("R/03_preparl.R")

source(here::here("R/00_helpers.R"))

# libraries

library(tidyverse)
library(readxl)
library(ausPH)


# Individual markers ####

## Education ####


### Australia ####

# Apply the check_elite_university function to each person's background
is_elite_uni_aus <- sapply(ausPH::getQualifications()$Qualification, check_elite_university)
aus_uni<-ausPH::getQualifications()
aus_uni$is_elite_uni<-is_elite_uni_aus

aus_uni<-aus_uni|>group_by(PHID)|>
  summarise(elite_uni=max(is_elite_uni))

# Apply the check_elite_school function to each person's background
is_elite_school_aus <- sapply(ausPH::getSchools()$secondary_school, check_elite_school)
aus_school<-ausPH::getSchools()
aus_school$is_elite_school<-is_elite_school_aus

aus_school<-aus_school|>group_by(PHID)|>
  summarise(elite_school=max(is_elite_school))




### Canada ####


can_edu<-get_education(legislatoR::get_core("can")$wikidataid)

# Apply the check_elite_university function to each person's background
is_elite_uni_can <- sapply(paste(can_edu$education_institution,
                                 can_edu$education_institution_parent),
                           check_elite_university)
can_edu$is_elite_uni<-is_elite_uni_can

# Apply the check_elite_school function to each person's background
is_elite_school_can <- sapply(paste(can_edu$education_institution,
                                    can_edu$education_institution_parent),
                              check_elite_school)
can_edu$is_elite_school<-is_elite_school_can


can_edu<-can_edu|>group_by(wikidataid)|>
  summarise(elite_school=max(is_elite_school),
            elite_uni=max(is_elite_uni))

 

### Ireland ####

ire_edu<-get_education(legislatoR::get_core("irl")$wikidataid)

# Apply the check_elite_university function to each person's background
is_elite_uni_ire <- sapply(paste(ire_edu$education_institution,
                                 ire_edu$education_institution_parent),
                           check_elite_university)
ire_edu$is_elite_uni<-is_elite_uni_ire

# Apply the check_elite_school function to each person's background
is_elite_school_ire <- sapply(paste(ire_edu$education_institution,
                                    ire_edu$education_institution_parent),
                              check_elite_school)
ire_edu$is_elite_school<-is_elite_school_ire




ire_edu<-ire_edu|>group_by(wikidataid)|>
  summarise(elite_school=max(is_elite_school),
            elite_uni=max(is_elite_uni))

### United Kingdom ####

gbr_edu<-get_education(legislatoR::get_core("gbr")$wikidataid)

# Apply the check_elite_university function to each person's background
is_elite_uni_gbr <- sapply(paste(gbr_edu$education_institution,
                                 gbr_edu$education_institution_parent),
                           check_elite_university)
gbr_edu$is_elite_uni <-is_elite_uni_gbr

# Apply the check_elite_school function to each person's background
is_elite_school_gbr <- sapply(paste(gbr_edu$education_institution,
                                    gbr_edu$education_institution_parent),
                              check_elite_school)
gbr_edu$is_elite_school<-is_elite_school_gbr


gbr_edu<-gbr_edu|>group_by(wikidataid)|>
  summarise(elite_school=max(is_elite_school),
            elite_uni=max(is_elite_uni))

## Gender ####

### Australia ####

aus_female<- ausPH::getIndividuals()|>select(PHID, Gender)|>
  mutate(Female= case_when(Gender=="Female"~1,
                           Gender=="Male"~0))|>
  select(-Gender)


### Canada ####

can_female <-readRDS("data/hansard/canada/canada_tables.rds")[[1]]|>
  select(pid,gender)|>
  mutate(Female= case_when(gender=="female"~1,
                           gender=="male"~0))|>
  select(-gender)

### Ireland ####

ire_female<-legislatoR::get_core("irl")|>select(wikidataid,sex)|>
  mutate(Female= case_when(sex=="female"~1,
                           sex=="male"~0))|>
  select(-sex)





### United Kingdom ####

gbr_female<-legislatoR::get_core("gbr")|>select(wikidataid,sex)|>
  mutate(Female= case_when(sex=="female"~1,
                           sex=="male"~0))|>
  select(-sex)

## Former Staffer ####

### Australia ####

aus_staff <- read_excel("~/Dropbox/aus_pol_career_transitions/working_data/inputs/mp_bios.xlsx")|>
  select(phid, PriorPol_S1,PriorPol_S2)|>
  mutate(PHID= gsub("phid/", "",phid),
         staffer= case_when(PriorPol_S1==1|PriorPol_S2==1~1,
                            .default = 0))|>
  select(-phid, -PriorPol_S1,-PriorPol_S2)

### Canada ####

can_staff <-readRDS("data/hansard/canada/canada_tables.rds")[[1]]|>
  select(pid,profession)

was_staffer<-sapply(can_staff$profession, check_staffing_job)

can_staff<-bind_cols(can_staff, staffer=was_staffer)

### Ireland ####

ire_staff<-legislatoR::get_profession("irl")|>
  select(wikidataid,activist)|>
  mutate(staffer = activist)|>
  select(-activist)




### United Kingdom ####

gbr_staff<- readRDS(paste0(here::here(),"/data/uk_occupation/uk_occupations.rds"))|>
  select(wikidataid, first, prin, prev)|>
  mutate(staffer= case_when(first==27|prin==27|prev==27~1,
                            .default = 0))|>
  select(-first, -prin, -prev)|>distinct()



## Major Party filter ####

### Australia ####

aus_parties<-getParties() |>
  mutate(major_party=case_when(Abbrev=='ALP'|Abbrev=='LIB'|
                                 Abbrev=='NPA'|Abbrev=='NP'|
                                 Name =="The Nationals"~TRUE,
                               .default = FALSE
  ))


### Canada ####

can_parties <-readRDS("data/hansard/canada/canada_tables.rds")[[4]]|>
  mutate(major_party=case_when(abbrev=='PC'|abbrev=='LIB'|abbrev=='CPC'|
                                 abbrev=='CON'~TRUE,
                               .default = FALSE
  ))

### Ireland ####

ire_parties<-legislatoR::get_political("irl")|>
  select(party)|> distinct()|>
  mutate(major_party=case_when(party=='Fianna Fáil'|
                                 party=='Fine Gael'|
                                 party=='Labour Party'|
                                 party=='Labour'|
                                 party=='Progressive Democrats'|
                                 party=='Green Party'|
                                 party=='Democratic Left'|
                                 party=='Clann na Talmhan'|
                                 party=='Clann na Poblachta'
                               ~TRUE,
                               .default = FALSE
  ))


### United Kingdom ####


gbr_parties<-legislatoR::get_political("gbr")|>group_by(party)|>
  summarise(n=n())|>
  mutate(major_party=case_when(party=='Conservative Party'|
                                 party=='Labour Party'|
                                 party=='Conservative'|
                                 party=='Liberal'|
                                 party=='Labour'|
                                 party=='Liberal Democrats'|
                                 party=='Labour and Co-operative'
                               ~TRUE,
                               .default = FALSE
  ))

# Merge ####

## Australia ####

aus_analysis_data<-readRDS( paste0(here::here(),"/data/working/aus_career_data.rds"))|>
  left_join(readRDS( paste0(here::here(),"/data/working/aus_speech_summary.rds")))|>
  left_join(aus_school)|>
  left_join(aus_uni)|>
  left_join(aus_female)|>
  left_join(aus_staff)|>
  left_join(aus_parties, by=join_by('Party'=='Name'))|>
  filter(isTRUE(major_party))



## Canada ####

can_analysis_data<-readRDS( paste0(here::here(),"/data/working/can_career_data.rds"))|>
  left_join(readRDS(paste0(here::here(),"/data/working/can_speech_summary.rds")))|>
  left_join(readRDS(paste0(here::here(),"/data/hansard/canada/fuzzy_canada.rds")))|>
  left_join(can_edu)|>
  left_join(can_female)|>
  left_join(can_staff)|>
  left_join(can_parties, by=join_by('partyid_id'=='partyid'))|>
  filter(isTRUE(major_party))



## Ireland ####

ire_analysis_data<-readRDS( paste0(here::here(),"/data/working/ire_career_data.rds"))|>
  left_join(readRDS( paste0(here::here(),"/data/working/ire_speech_summary.rds")))|>
  left_join(ire_edu)|>
  left_join(ire_female)|>
  left_join(ire_staff)|>
  left_join(ire_parties, by=join_by('party'=='party'))|>
  filter(isTRUE(major_party))



## United Kingdom ####

uk_analysis_data<-readRDS( paste0(here::here(),"/data/working/uk_career_data.rds"))|>
  left_join(readRDS( paste0(here::here(),"/data/working/uk_speech_summary.rds")))|>
  left_join(gbr_edu)|>
  left_join(gbr_female)|>
  left_join(gbr_staff)|>
  left_join(gbr_parties, by=join_by('party'=='party'))|>
  filter(isTRUE(major_party))

# Cropping data ####
# according to availability of both DV and IV data
## Australia ####
library(xtable)

aus_table_data <- aus_analysis_data|>group_by(session)|>
  mutate(session=as.character(session))|>
  summarise(`Prop. Ministers`=mean(!is.na(front_seniority)), 
            `Term Start`=median(session_start)|>as.character(),
            `Proportion MPs speaking`=mean(!is.na(number_speeches_first_term)),
            `First-term MPs`=n()
  ) 

aus_latex_table <- xtable(aus_table_data, 
                          caption = "Summary Statistics by Parliamentary Session - Australia",
                          label = "tbl-ausSessionSum")
print(aus_latex_table, 
      file = "drafts/tables/aus_session_summary.tex",
      include.rownames = FALSE,
      booktabs = TRUE)


## Canada ####
can_table_data <- can_analysis_data|>group_by(session)|>
  summarise(`Prop. Ministers`=mean(!is.na(posid)), 
            `Term Start`=median(startdate)|>as.character(),
            `Proportion MPs speaking`=mean(!is.na(count)),
            `First-term MPs`=n()
  ) 

can_latex_table <- xtable(can_table_data, 
                          caption = "Summary Statistics by Parliamentary Session - Canada",
                          label = "tbl-canSessionSum")
print(can_latex_table, 
      file = "drafts/tables/can_session_summary.tex",
      include.rownames = FALSE,
      booktabs = TRUE)


## Ireland ####
ire_table_data <- ire_analysis_data|>group_by(session)|>
  summarise(`Prop. Ministers`=mean(!is.na(m_position)), 
            `Term Start`=median(session_start)|>as.character(),
            `Proportion MPs speaking`=mean(!is.na(count)),
            `First-term MPs`=n()
  )

ire_latex_table <- xtable(ire_table_data, 
                          caption = "Summary Statistics by Parliamentary Session - Ireland",
                          label = "tbl-ireSessionSum")
print(ire_latex_table, 
      file = "drafts/tables/ire_session_summary.tex",
      include.rownames = FALSE,
      booktabs = TRUE)


## United Kingdom ####
uk_table_data <- uk_analysis_data|>group_by(session)|>
  summarise(`Prop. Ministers`=mean(!is.na(seniority)), 
            `Term Start`=median(session_start)|>as.character(),
            `Proportion MPs speaking`=mean(!is.na(number_speeches_first_term)),
            `First-term MPs`=n()
  )  

# United Kingdom
uk_latex_table <- xtable(uk_table_data, 
                         caption = "Summary Statistics by Parliamentary Session - United Kingdom",
                         label = "tbl-gbrSessionSum")
print(uk_latex_table, 
      file = "drafts/tables/gbr_session_summary.tex",
      include.rownames = FALSE,
      booktabs = TRUE)


#cropping
aus_analysis_data<-aus_analysis_data|>filter(session>=39 & session <=45)
can_analysis_data<-can_analysis_data|>filter(session>=10 & session <=39)
ire_analysis_data<-ire_analysis_data|>filter(session>=13 & session <=30)
uk_analysis_data<-uk_analysis_data|>filter(session<=57 )

# harmonising varnames ####

# preferred names (birthdate, session_start, session_end, n_speeches, role)

## Australia ####

aus_analysis_harmonised<-aus_analysis_data|>
  mutate(birthdate=case_when(DateOfBirth==''~ NA,
                             DateOfBirth=='1967' ~ ymd('1967-07-01'),
                             .default=ymd(DateOfBirth)),
         n_speeches=case_when(!is.na(number_speeches_first_term)~number_speeches_first_term,
                              .default=0),
         log_speeches=log(n_speeches+1),
         party=Party,
         session=as.character(session),
         age_entry=((session_start-birthdate)/365.25)|>as.numeric(),
         promoted_first_term = case_when(speech_window_end< session_end~1,
                                         .default=0),
         speeches_per_day= n_speeches/
           as.numeric(speech_window_end-speech_window_start),
         term_length=as.numeric(speech_window_end-speech_window_start),
         log_speeches_per_day=log(speeches_per_day)
  )|>
  select(-DateOfBirth, -number_speeches_first_term, -Party)


## Canada ####

can_analysis_harmonised<-can_analysis_data|>
  mutate(session_start=startdate,
         session_end=enddate,
         n_speeches=case_when(!is.na(count)~count,
                              .default=0),   
         log_speeches=log(n_speeches+1),
         staffer=as.numeric(staffer),
         session=as.character(session),
         party=name.x,
         age_entry=((session_start-birthdate)/365.25)|>as.numeric(),
         promoted_first_term = case_when(speech_window_end< session_end~1,
                                         .default=0),
         speeches_per_day= n_speeches/
           as.numeric(speech_window_end-speech_window_start),
         term_length=as.numeric(speech_window_end-speech_window_start),
         log_speeches_per_day=log(speeches_per_day)
         )|>filter(term_length> -200)|>
  select(-startdate, -enddate, -count, name.x)

## Ireland ####

ire_analysis_harmonised<-ire_analysis_data|>
  mutate(birthdate=as.Date(birth), 
         n_speeches=case_when(!is.na(count)~count,
                              .default=0),  
         log_speeches=log(n_speeches+1),
         staffer=as.numeric(staffer),
         age_entry=((session_start-birthdate)/365.25)|>as.numeric(),
         promoted_first_term = case_when(speech_window_end< session_end~1,
                                         .default=0),
         speeches_per_day= n_speeches/
           as.numeric(speech_window_end-speech_window_start),
         term_length=as.numeric(speech_window_end-speech_window_start),
         log_speeches_per_day=log(speeches_per_day),
         session=as.character(session)
         )|>
  select(-birth,-count)

## United Kingdom ####

uk_analysis_harmonised<-uk_analysis_data|>
  mutate(n_speeches=case_when(!is.na(number_speeches_first_term)~number_speeches_first_term,
                              .default=0),
         log_speeches=log(n_speeches+1),
         birthdate=as.Date(birth),
         session=as.character(session),
         age_entry=((session_start-birthdate)/365.25)|>as.numeric(),
         promoted_first_term = case_when(speech_window_end < session_end~1,
                                         .default=0),
         term_length=as.numeric(speech_window_end-speech_window_start),
         speeches_per_day= n_speeches/
           as.numeric(speech_window_end-speech_window_start),
         log_speeches_per_day=log(speeches_per_day)
         )|>
  select(-number_speeches_first_term,-birth)


# Save ####
saveRDS(aus_analysis_harmonised, paste0(here::here(),"/data/working/aus_analysis_data.rds"))
saveRDS(can_analysis_harmonised, paste0(here::here(),"/data/working/can_analysis_data.rds"))
saveRDS(ire_analysis_harmonised, paste0(here::here(),"/data/working/ire_analysis_data.rds"))
saveRDS(uk_analysis_harmonised, paste0(here::here(),"/data/working/uk_analysis_data.rds"))

