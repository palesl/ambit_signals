# create career frames for UK and Australian MPs.

# directory declaration 
here::i_am("R/02_speech_data.R")

## debug

debug=FALSE

# libraries

library(readr)
library(tibble)
library(lubridate)



#### Australia ####

# bring in career data

aus_career<-readRDS(paste0(here::here(),"/data/working/aus_career_data.rds"))

# load in speeches

infiles<-list.files(paste0(here::here(),"/data/hansard/australia"), full.names = TRUE)

if(debug){
  infiles<-sample(infiles,200)
}else{
  infiles<-sample(infiles,length(infiles))
}

aus_speech_list <- lapply(infiles,function(i){arrow::read_parquet(i)})

# removing columns to speed up data handling  

columns_to_remove <- c("name", "order", "speech_no", "page.no", "time.stamp", 'electorate',
                       "party","in.gov","first.speech","body","fedchamb_flag","question","answer",
                       "q_in_writing","gender","uniqueID","interject","div_flag","partyfacts_id")

aus_speech_list <- remove_columns_list(aus_speech_list, columns_to_remove)


aus_speech_df<-bind_rows(aus_speech_list)

#adding date
aus_speech_df$date<-as.Date(str_extract_all(rep(infiles,sapply(aus_speech_list, nrow)), "\\b\\d{4}-\\d{2}-\\d{2}\\b", simplify = TRUE))

# removing incomplete rows

aus_speech_df<-aus_speech_df|>filter(!is.na(name.id))

# join speeches to people

aus_career<-aus_career|>select(PHID,speech_window_start, speech_window_end)

aus_career_joined<-aus_career|>left_join(aus_speech_df, by=join_by("PHID"=="name.id"))

aus_career_joined$PHID|>unique()

# keeping within-window speech acts

speech<-aus_career_joined|>filter(!is.na(date))

speech_in_window<-speech|>filter(date>=speech_window_start&
                                   date<=speech_window_end)  

aus_speech_summary<-speech_in_window|>group_by(PHID)|>
  summarise(number_speeches_first_term=sum(!is.na(date)))


# saving number of sentences in first term to file
saveRDS(aus_speech_summary, paste0(here::here(),"/data/working/aus_speech_summary.rds"))


#### Canada ####


can_speeches<-readRDS("data/hansard/canada/canada_tables.rds")[[6]]


can_mps<-readRDS(paste0(here::here(),"/data/working/can_career_data.rds"))

joined_can <- can_mps|>
  left_join(can_speeches) |>
  filter(speechdate >= speech_window_start & speechdate <= speech_window_end)|>
  group_by(pid, speech_window_start, speech_window_end) |>
  summarise(count = n(), .groups = 'drop')

 
saveRDS(joined_can, paste0(here::here(),"/data/working/can_speech_summary.rds"))


#### Ireland #### 


ire_speeches <- read_delim(paste0(here::here(),"/data/hansard/ireland/Dail_debates_1919-2013.tab"), 
                   delim = "\t", escape_double = FALSE, 
                   col_types = cols(speech = col_skip()), 
                   trim_ws = TRUE)


ire_mps<-readRDS(paste0(here::here(),"/data/working/ire_career_data.rds"))

ire_joined <- ire_mps|>
  left_join(ire_speeches) |>
  filter(date >= speech_window_start & date <= speech_window_end) |>
  group_by(memberID, speech_window_start, speech_window_end) |>
  summarise(count = n(), .groups = 'drop')



 

saveRDS(ire_joined, paste0(here::here(),"/data/working/ire_speech_summary.rds"))




#### United Kingdom ####

# bring in career data

uk_career<-readRDS(paste0(here::here(),"/data/working/uk_career_data.rds"))

# load in speeches

infiles<-list.files(paste0(here::here(),"/data/hansard/uk"), full.names = TRUE)


uk_speech_list <- lapply(infiles,function(i){readRDS(i)})

# removing columns to speed up data handling  

columns_to_remove <- c( "date", "heading", "oral_heading", "sents", 'docid')

uk_speech_list_trim <- remove_columns_list(uk_speech_list, columns_to_remove)


uk_speech_df<-bind_rows(uk_speech_list_trim)

# reduce down to speeches not sentences
uk_speech_df<-uk_speech_df|>distinct()


#clean speeches by date

uk_speech_df$date<- as.Date(substr(uk_speech_df$speech_id, 26,35))



# make speeches linkable
uk_speech_df<-uk_speech_df|>left_join(member_person_twfy(), by=join_by('speaker'=='id'))


uk_speech_df<-uk_speech_df|>mutate(
  theyworkforyouID=case_when(is.na(theyworkforyouID)~gsub("uk.org.publicwhip/person/","",person)|>as.numeric(),
                             .default = theyworkforyouID)
)


# join speeches to people

uk_career<-uk_career|>select(wikidataid,theyworkforyouID,name,speech_window_start, speech_window_end)

uk_career_joined<-uk_career|>left_join(uk_speech_df)

# keeping within-window speech acts

no_speech<-uk_career_joined|>filter(is.na(speech_id))
speech<-uk_career_joined|>filter(!is.na(speech_id))

speech_in_window<-speech|>filter(date>=speech_window_start&
                                   date<=speech_window_end)  

uk_speech_summary<-bind_rows(no_speech,speech_in_window)|>group_by(wikidataid,name)|>
  summarise(number_speeches_first_term=sum(!is.na(speech_id)))


# saving number of sentences in first term to file
saveRDS(uk_speech_summary, paste0(here::here(),"/data/working/uk_speech_summary.rds"))

