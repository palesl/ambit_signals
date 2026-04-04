# Purpose: to fuzzy match uk occupation data from Norton and Cowley, to wikidataid standard.

# UK Occupations - wikidata ####

# directory declaration 
here::i_am("R/001_preprocessing_fuzzy_matches.R")
# source helper functions
source(paste0(here::here(),"/R/00_helpers.R"))
set.seed(123)

#libraries
library(fuzzyjoin)
library(tidyverse)
library(stringdist)

# dataset1 (norton and cowley)

filenames<-c(
  "data/uk_occupation/UKDA-4056-tab/tab/h056a.tab",
  "data/uk_occupation/UKDA-4056-tab/tab/h056b.tab",
  "data/uk_occupation/UKDA-4056-tab/tab/h056c.tab",
  "data/uk_occupation/UKDA-4056-tab/tab/h056d.tab"
)

cohorts<-list()

for(i in 1:4){
  cohorts[[i]]<-read.delim(filenames[i])
  cohorts[[i]]<-cohorts[[i]]|>select(name:second)
}
dataset1<-bind_rows(cohorts)|>select(-con)


# dataset2 (LegislatoR/wiki)

dataset2<-legislatoR::get_core('gbr')|>select(wikidataid,name, sex,birth )



# Convert gender to a common format
dataset1 <- dataset1 |>
  mutate(gen = ifelse(gen == 1, "male", "female"), 
         dob = as.character(dob))

dataset2 <- dataset2 |>
  mutate(sex = tolower(sex),
         birth_year = substr(as.character(birth), 1, 4))

# Convert names to lowercase to reduce mismatches due to case differences
dataset1$name <- tolower(dataset1$name)
dataset2$name <- tolower(dataset2$name)

# Split dataset2 name into first and last
dataset2 <- dataset2 |>
  separate(name, into = c("firstname", "lastname"), sep = " ") |>
  mutate(name = paste(lastname, firstname, sep = ", ")) |>
  select(-firstname, -lastname)

# perform fuzzy matches
fuzzy_matches_uk <- stringdist_inner_join(dataset1, dataset2, 
                                       by = c("name" = "name"),
                                       max_dist = 0.2, 
                                       method = "jw") |>
  filter(gen == sex & dob == birth_year)


out_uk_occupations<-fuzzy_matches_uk[sample(1:nrow(fuzzy_matches_uk), 20),]|>
  select(sex,birth_year, name.x, name.y)


# Canada Lipad - wikidata ####


# dataset1 (lipad)

canada_data<-readRDS("data/hansard/canada/canada_tables.rds")

dataset1<-canada_data[[1]]|>select(pid,firstname, lastname,gender, birthdate)

# dataset2 (LegislatoR/wiki)

dataset2<-legislatoR::get_core('can')|>select(wikidataid,name, sex,birth )

# Convert data to a common format


dataset1_clean <- dataset1 |>
  mutate(name = paste0(lastname,", ", firstname)|>tolower())

dataset2_clean <- dataset2 |>
  mutate(birth = as.Date(birth), 
         name =convert_name_format(name)|>
           tolower()|>as.character())

 
# perform fuzzy matches
fuzzy_matches_can <- stringdist_left_join(dataset1_clean, dataset2_clean, 
                                       by = c("name" = "name"),
                                       max_dist = 0.2, 
                                       method = "jw",
                                       distance_col="dist")|>
  group_by(pid)|>arrange(dist)|>
  filter(row_number() == 1) 

out_can_occupations<-fuzzy_matches_can[sample(1:nrow(fuzzy_matches_can), 20),]|>
  select(sex,birthdate, name.x, name.y)

# clean up and export ####


# actual data outputs
gbr_occupations<-fuzzy_matches_uk|>select(-const, -party, -second)|>distinct()
saveRDS(gbr_occupations, paste0(here::here(),"/data/uk_occupation/uk_occupations.rds"))

can_lipad<-fuzzy_matches_can|>select(pid, wikidataid, name.x,name.y)|>distinct()
saveRDS(can_lipad, paste0(here::here(),"/data/hansard/canada/fuzzy_canada.rds"))
 
# outputs for appendix


fuzzy_match_eval<-list(out_uk_occupations,out_can_occupations)

saveRDS(fuzzy_match_eval, paste0(here::here(),"/drafts/tables/fuzzy_matches.rds"))

