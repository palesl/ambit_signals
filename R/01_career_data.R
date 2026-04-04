# create career frames for UK and Australian MPs.

# directory declaration 
here::i_am("R/01_career_data.R")

# source helper functions
source(paste0(here::here(),"/R/00_helpers.R"))

# libraries

#### Australia ####

# get first parliamentary service...
library(ausPH)

aus_mps<- getIndividuals()|>select(-DisplayName, -Electorate)|>
  left_join(getParlService("all")) |>
  #taking the first session of each MPs
  group_by(PHID)|>
  mutate(first_date=min(DateStart))|>
  filter(MemberOrSenator=="Member")|>
  filter(DateStart==first_date)|>
  # only mps beginning in 1998 October or later
  filter(DateStart> as.Date("1998-10-01"))|>
  rename(session_start='DateStart',session_end='DateEnd')|>
  #removing first timers in the current parliament...
  ungroup()|>
  filter(!is.na(session_end))|>
  mutate(session=NA)

# checking to look at new intake by session...

# adding on parliamentary session 

parliaments<-getParliaments()

for (i in 1: nrow(parliaments)){
  aus_mps$session[aus_mps$session_start>=
                    parliaments$DateElection[i]]<-parliaments$PID[i]
}



# now adding on ministerial role...

aus_house_ministers<- getMinisters() |>
  filter(MPorSenator=="Member")|>
  select(PHID,Role,Entity,RDateStart,RDateEnd)|>
  rename(start_date='RDateStart',end_date='RDateEnd')

aus_house_shadows<- getShadowMinisters() |>
  filter(MPorSenator=="Member")|>
  select(PHID,Role,Entity,RDateStart,RDateEnd)|>
  rename(start_date='RDateStart',end_date='RDateEnd')

aus_house_frontbenchers<- bind_rows(getShadowMinisters(), getMinisters()) |>
  filter(MPorSenator=="Member")|>
  select(PHID,Role,Entity,RDateStart,RDateEnd)|>
  rename(start_date='RDateStart',end_date='RDateEnd')

# first ministers

first_min_aus<-aus_house_ministers|>
  #getting first appointment (either min or shadow)
  group_by(PHID)|>
  mutate(first_start_date=min(start_date))|>
  filter(first_start_date==start_date)|>
  #taking the approximate most senior first role for when the MP takes two roles at once
  ungroup()|>
  mutate(seniority=case_when(grepl("Cabinet|Attorney-General|Postmaster-General|Treasurer|Manager of ",Role)~2,
                             grepl("Leader|Prime Minister",Role)~3,
                             .default = 1)
  )|>group_by(PHID)|>
  filter(seniority==max(seniority))|>
  filter(row_number() == 1)|>
  mutate(end_date=case_when(is.na(end_date)~as.Date("2099-01-01"),
                            .default = end_date))
names(first_min_aus)[2:7]<-paste0("min_",names(first_min_aus)[2:7])

# first shadow ministers

first_shad_aus<-aus_house_shadows|>
  #getting first appointment (either min or shadow)
  group_by(PHID)|>
  mutate(first_start_date=min(start_date))|>
  filter(first_start_date==start_date)|>
  #taking the approximate most senior first role for when the MP takes two roles at once
  ungroup()|>
  mutate(seniority=case_when(grepl("Cabinet|Attorney-General|Postmaster-General|Treasurer|Manager of ",Role)~2,
                             grepl("Leader|Prime Minister",Role)~3,
                             .default = 1)
  )|>group_by(PHID)|>
  filter(seniority==max(seniority))|>
  filter(row_number() == 1)|>
  mutate(end_date=case_when(is.na(end_date)~as.Date("2099-01-01"),
                            .default = end_date))
names(first_shad_aus)[2:7]<-paste0("shad_",names(first_shad_aus)[2:7])


# first frontbench role of either type 

first_front_aus<-aus_house_frontbenchers|>
  #getting first appointment (either min or shadow)
  group_by(PHID)|>
  mutate(first_start_date=min(start_date))|>
  filter(first_start_date==start_date)|>
  #taking the approximate most senior first role for when the MP takes two roles at once
  ungroup()|>
  mutate(seniority=case_when(grepl("Cabinet|Attorney-General|Postmaster-General|Treasurer|Manager of ",Role)~2,
                             grepl("Leader|Prime Minister",Role)~3,
                             .default = 1)
  )|>group_by(PHID)|>
  filter(seniority==max(seniority))|>
  filter(row_number() == 1)|>
  mutate(end_date=case_when(is.na(end_date)~as.Date("2099-01-01"),
                            .default = end_date))
names(first_front_aus)[2:7]<-paste0("front_",names(first_front_aus)[2:7])

# joining...

aus_mps<-aus_mps|>left_join(first_min_aus)|>left_join(first_shad_aus)|>left_join(first_front_aus)

#cleaning DVs...

aus_mps$promoted_min<-0
aus_mps$promoted_min[!is.na(aus_mps$min_Role)]<-1


aus_mps$promoted_shad<-0
aus_mps$promoted_shad[!is.na(aus_mps$shad_Role)]<-1

aus_mps$promoted_front<-0
aus_mps$promoted_front[!is.na(aus_mps$front_Role)]<-1

# window to capture speeches

aus_mps<-aus_mps|>group_by(PHID)|>mutate(speech_window_start=session_start,
                                         speech_window_end= min(c(session_end,front_start_date),na.rm=T))

# adding first-term 2cp

two_cp<-get2CP(include_byelections = T)|>filter(Status=="Elected")|>
  select(Name,Year,margin_percentage_2cp)|>
  rename(Electorate="Name")|>
  group_by(Electorate, Year)|>
  filter(margin_percentage_2cp==max(margin_percentage_2cp))

aus_mps$Year<-substr(as.character(aus_mps$session_start),1,4)|>as.numeric()

aus_mps<-aus_mps|>left_join(two_cp)
aus_mps$margin_percentage_2cp<-aus_mps$margin_percentage_2cp-50


# save aus career data

saveRDS(aus_mps, paste0(here::here(),"/data/working/aus_career_data.rds"))

#### Canada ####


canada_data<-readRDS("data/hansard/canada/canada_tables.rds")

can_individuals<-canada_data[[1]]

# first appointment

can_first_appointments<-canada_data[[2]]|>
  filter(!grepl("Opposition",positionname),
         !grepl("Speaker ",positionname),
         !grepl("Conservative ",positionname),
         !grepl("Liberal",positionname),
         !grepl("N.D.P.",positionname),
         !grepl("Conservative ",positionname),
         !grepl("Social Credit Party ",positionname),
         !grepl("Conservative ",positionname),
         !grepl(" Caucus",positionname),
         !grepl("Bloc ",positionname),
         !grepl("Reform Party ",positionname),
         !grepl("Canadian Alliance ",positionname),
         !grepl("PC/DR",positionname),
         !grepl("Whip of the ", positionname)
  )|>
  group_by(pid_id)|>
  arrange(startdate)|>
  filter(row_number() == 1)|>
  arrange(positionname)

names(can_first_appointments)[3]<-'m_startdate'
names(can_first_appointments)[4]<-'m_enddate'


# linked to first term career...

can_service<-canada_data[[5]] |> arrange(startdate)|>
  group_by(pid)|>
  filter(row_number() == 1) |>
  left_join(canada_data[[4]]|>select(partyid, name),
            by=join_by("partyid_id"=='partyid'))


# linking individuals to first term...

can_mps<-can_service|>
  left_join(can_individuals|>
              select(pid,fulltitle,gender,birthdate,
                     profession, ))|>
  select(pid,fulltitle, cid, riding,partyid_id,name,gender,birthdate,
         profession,startdate,enddate)|>
  left_join(can_first_appointments,by = join_by('pid'=='pid_id'))|>
  mutate(session=NA)

# grouping by session cohort

can_parliaments <-  canada_data[[3]]|>group_by(parlnum)|>
  arrange(startdate)|>
  filter(row_number() == 1)|>
  select(parlnum,startdate)


for (i in 1: nrow(can_parliaments)){
  can_mps$session[can_mps$startdate>=can_parliaments$startdate[i]]<-can_parliaments$parlnum[i]
}  


# window to capture speeches

can_mps<-can_mps|>group_by(pid)|>mutate(speech_window_start=startdate,
                                        speech_window_end= min(c(enddate,m_startdate),na.rm=T),
                                        speech_window_end= case_when(speech_window_end<speech_window_start~speech_window_start,
                                                                     .default=speech_window_end),
                                        window_length=speech_window_end-speech_window_start)


can_mps<-can_mps|>filter(!is.infinite(speech_window_end))

#cleaning DV...

can_mps$promoted_min<-0
can_mps$promoted_min[!is.na(can_mps$posid)]<-1

saveRDS(can_mps, paste0(here::here(),"/data/working/can_career_data.rds"))




#### Ireland ####

# ministerial appointments

ire_ministers <- read.delim("data/ireland ministers/Dail_debates_1937-2011_ministers.tab")

ire_ministers$start_date<-as.Date(ire_ministers$start_date)
ire_ministers$memberID<-as.numeric(ire_ministers$memberID)

ire_ministers<-ire_ministers|>filter(!is.na(memberID))

# correcting which of the three pat gallaghers became a minister (pat 'the cope' gallagher was the minister (id:446))
ire_ministers$memberID[ire_ministers$memberID==445]<-446

# correcting which of the three Tom McEllistrims of Kerry became a minister (Middle Tom did (id:720))
ire_ministers$memberID[ire_ministers$memberID==1821]<-720




ire_ministers <- ire_ministers |> group_by(memberID)|>
  mutate(earliest=min(start_date))|>
  filter(earliest==start_date)|>
  select(-earliest)|>
  summarise(start_date=start_date[1],
            position=position[1])

names(ire_ministers)[2]<-'m_startdate'
names(ire_ministers)[3]<-'m_position'

ire_mps<-legislatoR::get_ids('irl')|>select(wikidataid, dpsi)|>
  left_join(legislatoR::get_core('irl'))|>
  left_join(legislatoR::get_political('irl'))|>arrange(session_start)|>
  group_by(wikidataid)|>
  filter(row_number() == 1)|>
  rename(memberID="dpsi")|>
  left_join(ire_ministers)


ire_mps<-ire_mps|>group_by(wikidataid)|>
  mutate(speech_window_start=session_start,
         speech_window_end= min(c(session_end,m_startdate),na.rm=T))


#cleaning DV...

ire_mps$promoted_min<-0
ire_mps$promoted_min[!is.na(ire_mps$m_position)]<-1

saveRDS(ire_mps, paste0(here::here(),"/data/working/ire_career_data.rds"))




#### United Kingdom ####

# get first parliamentary service...

uk_mps<-getIndividualsUK()|>left_join(getParlServiceUK()) |># this throws up some many to many comparisons, these are all 19th C or older
  #taking the first session of each MPs
  group_by(wikidataid)|>
  mutate(first_session=min(session))|>
  filter(session==first_session)|>
  # only mps beginning in 1974 October or later
  filter(session_start> as.Date("1974-10-01"))


# now adding on frontbench of either gov or opp role...



gbr_ministers_2016_2025 <-getFrontbenchersUK()|>
  mutate(seniority=case_when(type=="Whip"~1,
                             type=="Outer Ministry"~2,
                             type=="Cabinet"~3,
                             type=="Leader"~4),
         end_date = case_when(is.na(end_date)~as.Date("2025-05-17"),#update later if need be
                              .default=end_date))|>
  select(theyworkforyouID,start_date ,end_date,seniority)|>
  filter(end_date>as.Date("2016-01-01"))

gbr_ministers_1979_2016<-read_csv("data/uk_ministerial_appointments/UK HoC Leadership Data 1979-2016.csv")|>
  pivot_longer(cols = `1979_5`:`2016_8`, names_to = "date", 
               values_to = "position")|>
  filter(position>1)|>
  mutate(year = substr(date, 1,4), 
         month = gsub("^.{5}","",date),
         date = as.Date(paste( year, month, "01", sep = "-"), format = "%Y-%m-%d"))|>
  group_by(PubWhipID,Full.Name, position)|>
  summarise(start_date=min(date),
            end_date=max(date))|>
  mutate(theyworkforyouID=PubWhipID,
         seniority= case_when(position==8~NA,
                              position==7~3,
                              position==6~2,
                              position==5~2,
                              position==4~1,
                              position==3~2,
                              position==2~NA
         ))|>
  ungroup()|>
  filter(!is.na(seniority))|>
  select(theyworkforyouID, start_date, end_date, seniority)

gbr_ministers<-bind_rows(gbr_ministers_1979_2016,
                         gbr_ministers_2016_2025)


first_front_uk<- gbr_ministers |>
  #getting first appointment (either min or shadow)
  group_by(theyworkforyouID)|>
  mutate(first_start_date=min(start_date))|>
  filter(first_start_date==start_date)|>
  #taking the approximate most senior first role for when the MP takes two roles at once
  ungroup()|>
  mutate()|>group_by(theyworkforyouID)|>
  filter(seniority==max(seniority))|>
  filter(row_number() == 1)|>
  select(theyworkforyouID,start_date ,end_date,first_start_date,seniority)




# merging

uk_mps<-uk_mps|>
  left_join(first_front_uk)

#cleaning DV...


uk_mps$promoted_front <-0
uk_mps$promoted_front[!is.na(uk_mps$seniority)]<-1

# window to capture speeches

uk_mps<-uk_mps|>mutate(speech_window_start=session_start,
                       speech_window_end= min(c(session_end, start_date),na.rm=T),
                       speech_window_end= case_when(speech_window_end<speech_window_start~speech_window_start,
                                                    .default=speech_window_end),
                       window_days=speech_window_end-speech_window_start)





# save uk career data

saveRDS(uk_mps, paste0(here::here(),"/data/working/uk_career_data.rds"))

