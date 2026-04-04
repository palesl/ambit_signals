## providing data provision functions for processing later


#libraries

library(tidyverse)
library(jsonlite)
library(WikidataQueryServiceR)
library(legislatoR)
library(RPostgreSQL)
library(DBI)
library(RPostgres)
library(httr)
library(jsonlite)

# directory declaration 
here::i_am("R/00_helpers.R")

# get individuals from legislator and link to they work for you 
getIndividualsUK<- function(){
  query <- "SELECT ?item ?itemLabel ?theyworkforyouID
WHERE {
  ?item wdt:P2171 ?theyworkforyouID.
  SERVICE wikibase:label { bd:serviceParam wikibase:language 'en'. }
}"
  
  link <- query_wikidata(query)   |>distinct()
  link$item<-gsub("http://www.wikidata.org/entity/",'',link$item)
  names(link)[1]<-"wikidataid"
  persons<-legislatoR::get_core("gbr")
  persons<-persons|>left_join(link)
  return(persons)
}


# get parliamentary service uk
getParlServiceUK<-function(){
  get_political("gbr")
}



### get UK ministers and shadow ministers from twfy, classify according to seniority
getFrontbenchersUK <- function(){
  raw<-fromJSON("data/uk_ministerial_appointments/ministers-2010.json")$memberships
  out<-raw|>filter(source=="datadotparl/oppositionpost"|
                     source=="datadotparl/governmentpost")|>
    mutate(year_start=substr(start_date,1,4)|>as.numeric())|>
    filter(year_start>=1974)|>
    mutate(gov_opp= case_when(source=="datadotparl/oppositionpost"~"opposition",
                              .default = "government"),
           type = case_when(grepl("Minister of State",role)~"Outer Ministry",
                            grepl("Secretary of State",role)~"Cabinet",
                            grepl("Shadow Minister",role)~"Outer Ministry",
                            grepl("Whip",role)~"Whip",
                            grepl("Foreign Secretary",role)~"Cabinet",
                            grepl("Home Secretary",role)~"Cabinet",
                            grepl("Solicitor General",role, fixed = T)~"Outer Ministry",
                            grepl("Paymaster General",role, fixed = T)~"Outer Ministry",
                            grepl("Advocate General",role, fixed = T)~"Outer Ministry",
                            grepl("Minister (Cabinet",role, fixed = T)~"Outer Ministry",
                            grepl("Chief Secretary to the Treasury",role, fixed = T)~"Outer Ministry",
                            grepl("Liberal Democrat Spokesperson",role, fixed = T)~"Cabinet",
                            grepl("Spokesperson",role, fixed = T)~"Outer Ministry",
                            grepl("Attorney General",role, fixed = T)~"Cabinet",
                            grepl("Attorney-General",role, fixed = T)~"Cabinet",
                            grepl("Leader of the House of Commons",role, fixed = T)~"Cabinet",
                            grepl("Parliamentary Under",role)~"Outer Ministry",
                            grepl("Shadow Spokesperson",role)~"Outer Ministry",
                            grepl("Lord Commissioner of HM Treasury",role)~"Outer Ministry",
                            grepl("Vice-Chamberlain (HM Household)",role, fixed = T)~"Whip",
                            grepl("Vice-Chamberlain of HM Household",role, fixed = T)~"Whip",
                            grepl("Lord Chamberlain (HM Household)",role, fixed = T)~"Whip",
                            grepl("Leader of HM Official Opposition",role, fixed = T)~"Leader",
                            grepl("The Prime Minister",role, fixed = T)~"Leader",
                            grepl("Chancellor of the Duchy",role, fixed = T)~"Cabinet",
                            grepl("Minister for Women",role, fixed = T)~"Cabinet",
                            grepl("Chancellor of the Exchequer",role, fixed = T)~"Cabinet",
                            grepl("Minister without Portfolio",role, fixed = T)~"Cabinet",
                            grepl("Cabinet Minister",role, fixed = T)~"Cabinet",
                            grepl("Minister (",role, fixed = T)~"Outer Ministry",
                            grepl("Deputy Prime Minister",role, fixed = T)~"Cabinet",
                            grepl("Deputy Leader of the Official Opposition",role, fixed = T)~"Cabinet",
                            grepl("Lord President of the Council",role, fixed = T)~"Cabinet",
                            grepl("Lord Chancellor",role, fixed = T)~"Cabinet",
                            grepl("Parliamentary Secretary",role, fixed = T)~"Outer Ministry",
                            .default = "Outer Ministry"
                            
           )
           
    )|>
    filter(!grepl("Lords", role))|>
    mutate(theyworkforyouID=gsub("uk.org.publicwhip/person/","",person_id)|>as.numeric())|>
    select(-id, -source,-person_id,-organization_id)
  
  out$start_date<-as.Date(out$start_date)
  out$end_date<-as.Date(out$end_date)
  return(out)
} 

# function to allow linkage of uk speech data with MP data
member_person_twfy<-function(){
  raw<-fromJSON("data/uk_ministerial_appointments/people.json")
  raw<-raw$memberships
  raw<-raw|>select(person_id,id)
  raw$theyworkforyouID<-gsub("uk.org.publicwhip/person/","",raw$person_id)|>as.numeric()
  
  people<-fromJSON("data/uk_ministerial_appointments/people.json")
  people<-people$persons
  return(raw)
}



# Function to remove selected columns from a single dataframe
remove_columns <- function(df, columns_to_remove) {
  df <- df[, !(names(df) %in% columns_to_remove)]
  return(df)
}

# Function to remove selected columns from a list of dataframes
remove_columns_list <- function(df_list, columns_to_remove) {
  cleaned_df_list <- lapply(df_list, function(df) remove_columns(df, columns_to_remove))
  return(cleaned_df_list)
}

# vector splitter to feed smaller chuncks to sparql 
split_vector <- function(long_vector, chunk_size) {
  # Split the long vector into chunks of 'chunk_size'
  split_list <- split(long_vector, ceiling(seq_along(long_vector) / chunk_size))
  
  return(split_list)
}

#Elite Education ####


# Function to query educational institutions (P69) for a list of Wikidata people IDs
get_education <- function(wikidata_ids) {
  
  # out df
  clean_df<-data_frame()
  # split wikidata ids into groups of 400
  
  wiki_list<-split_vector(wikidata_ids, 400)
  
  for(list in 1:length(wiki_list)){
    
    # Construct the SPARQL query
    sparql_query <- sprintf("
    SELECT ?person ?personLabel ?education ?educationLabel ?parentInstitution ?parentInstitutionLabel WHERE {
      VALUES ?person { %s }
      ?person wdt:P69 ?education.
      
      # Capture part of relationships (P361)
      OPTIONAL {
        ?education wdt:P361 ?parentInstitution.
      }
      
      SERVICE wikibase:label { bd:serviceParam wikibase:language '[AUTO_LANGUAGE],en'. }
    }", 
                            paste(sprintf("wd:%s", wiki_list[[list]]), collapse = " ")
    )
    
    # Send the query to the Wikidata Query Service
    response <- GET("https://query.wikidata.org/sparql",
                    query = list(query = sparql_query),
                    add_headers(Accept = "application/sparql-results+json"))
    
    # Check if the request was successful
    if (status_code(response) != 200) {
      stop("Failed to fetch data from Wikidata.")
    }
    
    # Parse the JSON response
    result <- fromJSON(content(response, "text", encoding = "UTF-8"))
    
    # Convert the response to a data frame
    results_df <- as.data.frame(result$results$bindings)
    
    # Clean the data frame for easier reading
    
    results_df$wikidataid<-gsub("http://www.wikidata.org/entity/","", results_df$person$value)
    results_df$education_institution<-results_df$educationLabel$value
    results_df$education_institution_parent<-results_df$parentInstitutionLabel$value
    
    loop_clean_df<-results_df|>dplyr::select(wikidataid,education_institution,
                                             education_institution_parent)
    
    clean_df<-bind_rows(clean_df,loop_clean_df)
    
  }
  
  return(clean_df)
}



university_rankings <- data.frame(
  `ARWU 2024`  = c("Harvard University", "Stanford University", "Massachusetts Institute of Technology (MIT)",
                   "University of Cambridge", "University of California, Berkeley", "Princeton University",
                   "University of Oxford", "Columbia University", "California Institute of Technology",
                   "University of Chicago", "University of Melbourne","University of Toronto", "Trinity College Dublin"),
  `Times Higher 2024`  = c("University of Oxford", "Stanford University", "Massachusetts Institute of Technology",
                           "Harvard University", "University of Cambridge", "Princeton University",
                           "California Institute of Technology", "Imperial College London",
                           "University of California, Berkeley", "Yale University",
                           "University of Melbourne","University of Toronto", "Trinity College Dublin"),
  `QS 2025`  = c("Massachusetts Institute of Technology (MIT)", "Imperial College London", "University of Oxford",
                 "Harvard University", "University of Cambridge", "Stanford University",
                 "ETH Zurich", "National University of Singapore (NUS)", "University College London",
                 "California Institute of Technology (Caltech)", "University of Melbourne","University of Toronto", "Trinity College Dublin")
)



## compressing to vector, adding abbreviations.
elite_universities <- university_rankings|> unlist()|>unique()|>sort()

elite_universities <- c(elite_universities,"Caltech","MIT","NUS",
                        "Oxford University","Cambridge University", "UCL",
                        "Melbourne University", "TCD"
                        )

prestigious_schools <- c(
  # England + Wales
  "Eton College",
  "Harrow School",
  "Winchester College",
  "Westminster School",
  "Rugby School",
  "Shrewsbury",
  "Merchant Taylors'",
  "St Paul's School",
  "Charterhouse",
  "Ampleforth College",
  "King's College School, Wimbledon",
  "Tonbridge School",
  "Cheltenham Ladies' College",
  "Wycombe Abbey",
  "Sevenoaks School",
  # Scotland
  "Fettes College", 
  "The Edinburgh Academy", 
  "George Watson's College", 
  "St. Aloysius' College", 
  "Gordonstoun School", 
  "Merchiston Castle School", 
  "Hutchesons' Grammar School", 
  "Stewart's Melville College",
  # Australia
  "Sydney Grammar School","Sydney Boys' Grammar School",
  "Melbourne Grammar School",
  "The King's School",
  "Scotch College, Melbourne","Scotch College Melbourne",
  "Geelong Grammar School",
  "Wesley College, Melbourne","Wesley College Melbourne",
  "St Joseph's College, Sydney",
  "St Peter's College, Adelaide",
  "Brisbane Grammar School",
  "The Scots College",
  "Shore School",
  "Haileybury College",
  "Cranbrook School",
  "Pymble Ladies College",
  "Ascham School",
  #canada
  "Upper Canada College",
  "St. Michael's College School",
  "Bishop Strachan School",
  "St. George's School",
  "Branksome Hall",
  "Ridley College",
  "Appleby College",
  "Shawnigan Lake School",
  "Lakefield College School",
  "Vancouver College",
  "Ashbury College",  
  "Elmwood School",    
  "Selwyn House School",   
  "Lower Canada College",
  # ireland
  "Blackrock College", 
  "St. Michael's College", 
  "Gonzaga College", 
  "Clongowes Wood College", 
  "Belvedere College", 
  "Castleknock College", 
  "The King's Hospital School", 
  "Wesley College", 
  "Loreto College, St. Stephen's Green", 
  "Alexandra College"
)

# Function to check if any elite university name is in the person's background
check_elite_university <- function(background) {
  any(sapply(elite_universities, function(uni) grepl(uni, background, ignore.case = TRUE)))
}

# Function to check if any elite university name is in the person's background
check_elite_school <- function(background) {
  any(sapply(prestigious_schools, function(school) grepl(school, background, ignore.case = TRUE)))
}


# Staffing Jobs ####

# Function to query educational institutions (P69) for a list of Wikidata people IDs
get_positions <- function(wikidata_ids) {
  
  # out df
  clean_df<-data_frame()
  # split wikidata ids into groups of 400
  
  wiki_list<-split_vector(wikidata_ids, 400)
  
  for(list in 1:length(wiki_list)){
    
    # Construct the SPARQL query
    sparql_query <- sprintf("
    SELECT ?person ?personLabel ?education ?educationLabel ?parentInstitution ?parentInstitutionLabel WHERE {
      VALUES ?person { %s }
      ?person wdt:P69 ?education.
      
      # Capture part of relationships (P361)
      OPTIONAL {
        ?education wdt:P361 ?parentInstitution.
      }
      
      SERVICE wikibase:label { bd:serviceParam wikibase:language '[AUTO_LANGUAGE],en'. }
    }", 
                            paste(sprintf("wd:%s", wiki_list[[list]]), collapse = " ")
    )
    
    # Send the query to the Wikidata Query Service
    response <- GET("https://query.wikidata.org/sparql",
                    query = list(query = sparql_query),
                    add_headers(Accept = "application/sparql-results+json"))
    
    # Check if the request was successful
    if (status_code(response) != 200) {
      stop("Failed to fetch data from Wikidata.")
    }
    
    # Parse the JSON response
    result <- fromJSON(content(response, "text", encoding = "UTF-8"))
    
    # Convert the response to a data frame
    results_df <- as.data.frame(result$results$bindings)
    
    # Clean the data frame for easier reading
    
    results_df$wikidataid<-gsub("http://www.wikidata.org/entity/","", results_df$person$value)
    results_df$education_institution<-results_df$educationLabel$value
    results_df$education_institution_parent<-results_df$parentInstitutionLabel$value
    
    loop_clean_df<-results_df|>dplyr::select(wikidataid,education_institution,
                                             education_institution_parent)
    
    clean_df<-bind_rows(clean_df,loop_clean_df)
    
  }
  
  return(clean_df)
}

staffing_jobs<-c(
  # Canada
  'political assistant',
  'political adviser',
  'policy adviser',
  'political attach',
  'political administrator',
  'policy analyst',
  'political organizer',
  'political officer'
  
)

check_staffing_job <- function(background) {
  any(sapply(staffing_jobs, function(staff) grepl(staff, background, ignore.case = TRUE)))
}


# reformatting name
convert_name_format <- function(names) {
  sapply(names, function(name) {
    # Split the name at spaces
    name_parts <- strsplit(name, " ")[[1]]
    # Determine the last name based on the presence of a hyphen or by taking the last element
    if (grepl("-", name_parts[length(name_parts)])) {
      last_name <- name_parts[length(name_parts)]
    } else {
      last_name <- name_parts[length(name_parts)]
      name_parts <- name_parts[-length(name_parts)]
    }
    # Combine the first names and initials
    first_names <- paste(name_parts, collapse = " ")
    # Create the new format
    paste(last_name, first_names, sep = ", ")
  })
}

#Canada Postgres ####

# # Load PostgreSQL driver
# drv <- dbDriver("PostgreSQL")
# 
# # Create a connection
# con <- dbConnect(RPostgres::Postgres(),
#                  dbname = "Canada_Hansard",
#                  host = "localhost",
#                  port = 5555,
#                  user = "postgres",
#                  password = "")
# 
# tables <- dbListTables(con)
# 
# # get our tables...
# 
# print(tables)
# individuals <- dbGetQuery(con, "SELECT * FROM dilipadsite_member")
# 
# min_positions <- dbGetQuery(con, "SELECT * FROM dilipadsite_position")
# 
# parl_sessions <- dbGetQuery(con, "SELECT * FROM dilipadsite_parlsess")
# 
# parties <- dbGetQuery(con, "SELECT * FROM dilipadsite_party")
# 
# commons_service <- dbGetQuery(con, "SELECT * FROM dilipadsite_constituency")
# 
# speeches <- dbGetQuery(con, "SELECT speechdate,pid 
#                        FROM dilipadsite_basehansard")
# 
# # start reshaping the data...
# 
# canada_data<-list(individuals ,min_positions,parl_sessions,parties,commons_service,speeches)
# 
# saveRDS(canada_data,"data/hansard/canada/canada_tables.rds")