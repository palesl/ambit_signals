# models 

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


rm(list = ls())

# set.seed

set.seed(999)


# directory declaration 
here::i_am("R/05_analysis.R")

# read in data 

aus  <- readRDS(paste0(here::here(),"/data/working/aus_analysis_data.rds"))
can  <- readRDS(paste0(here::here(),"/data/working/can_analysis_data.rds"))
ire  <- readRDS(paste0(here::here(),"/data/working/ire_analysis_data.rds"))
gbr  <- readRDS(paste0(here::here(),"/data/working/uk_analysis_data.rds"))

can_post_war<-can|>filter(speech_window_start>=as.Date('1945-01-01'))

# Coefficient maps ####

coef_labels<-c("log_n_speeches_per_year" = "Ln(Speeches/Year)",
               "std_speeches_per_year"= "Std(Speeches/Year)",
               
               "elite_uni" = "Elite University", 
               "b_elite_uni" = "Elite University", 
               
               "elite_school" = "Elite School", 
               "b_elite_school" = "Elite School", 
               
               
               "staffer" = "Former Staffer",
               "b_staffer" = "Former Staffer",
               
               
               "Female" = "Female",
               "b_Female" = "Female",
               
               "age_entry" = "Age of Entry",
               
               "term_length" = "Speech Window (Days)",
               "b_term_length" = "Speech Window (Days)",
               "log(term_length + 1)"="Ln(Term Length)",
               
               
               '(Intercept)' = "Intercept",
               
               'b_Intercept' = "Intercept",
               'sd_party__Intercept' = "Party Intercept",
               'sd_session__Intercept' = "Session Intercept"
)

custom_row <- tibble::tibble(
  term = "Fixed Effects Included",
  Model1 = "Yes",
  Model2 = "Yes"
)

# Study 1: Comparative findings with meta analysis ####

## Study 1a: rob. poiss. RR meta analysis (standardised speeches) ####

# estimating the standardised effect of speeches

# load and deal with data

# model set functions
model_set_rr<-function(dat){
  out<-dat|>ungroup()|>select(session,party,age_entry,staffer, elite_school,elite_uni,Female,
                              n_speeches, promoted_min, term_length)
  return(out)
}

model_set_ire_rr<-function(dat){
  out<-dat|>ungroup()|>select(session,party,age_entry, elite_school,elite_uni,Female,
                              n_speeches, promoted_min, term_length)
  return(out)
}

model_set_gbr_rr<-function(dat){
  out<-dat|>ungroup()|>select(session,party,age_entry,staffer, elite_school,elite_uni,Female,
                              n_speeches, promoted_front, term_length)
  return(out)
}


pval_to_thresholds <- function(p) {
  ifelse(p < 0.001, "p < 0.001",
         ifelse(p < 0.01, "p < 0.01",
                ifelse(p < 0.05, "p < 0.05",
                       ifelse(p < 0.1, "p < 0.1", "p >= 0.1")
                )
         )
  )
}

pval_to_stars <- function(p) {
  ifelse(p < 0.001, "***",
         ifelse(p < 0.01, "**",
                ifelse(p < 0.05, "*",
                       ifelse(p < 0.1, "", " ")
                )
         )
  )
}

# Function to estimate relative risk
estimate_relative_risk <- function(data, country_name) {
  
  formula<-"promoted_min~std_speeches_per_year+staffer+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
  # dataset 
  
  # exception for irish case which has no staffer data
  if (country_name=="Ireland"){
    
    formula<-"promoted_min~std_speeches_per_year+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
    
    data_clean<- model_set_ire_rr(data)|>
      mutate( 
        n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
    sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches, -log_n_speeches_per_year)
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  if (country_name=="UK"){
    
    formula<-"promoted_front~std_speeches_per_year+staffer+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
    
    data_clean<- model_set_gbr_rr(data)|>
      mutate( 
        n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
    sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches, -log_n_speeches_per_year)
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  else{
    # dataset and model for other countries
    data_clean<- model_set_rr(data)|>
      mutate( 
        n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
    sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches, -log_n_speeches_per_year)
    
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  
  
  
  
  # iterating over imputed models
  
  # Initialize lists to store results
  estimates_list <- list()
  vcov_list <- list()
  dispersion_list<-list()
  dispersion_list_p<-list()
  model_chisq<-list()
  model_df<-list()
  aic_value<-list()
  
  # Loop over each imputed dataset
  for (i in 1:imp_data$m) {
    # Complete the ith imputed dataset
    imputed_dataset <- complete(imp_data, action = i)
    
    # Fit the linear model
    fit <- glm(formula, 
               family=poisson(link='log'),
               data = imputed_dataset)
    
    # Calculate robust covariance matrix (HC3 is generally recommended)
    robust_cov <- vcovHC(fit, type = "HC0")
    
    # Extract coefficients
    estimates_list[[i]] <- coef(fit)
    
    # Store the robust covariance matrix
    vcov_list[[i]] <- robust_cov
    
    # testing overdispersion
    
    dispersion_list[[i]] <- AER::dispersiontest(fit)$estimate
    dispersion_list_p[[i]] <- AER::dispersiontest(fit)$p.value
    
    
    summary_fit<-summary(fit)
    model_chisq[[i]]<-summary_fit$null.deviance-summary_fit$deviance
    model_df[[i]]<-summary_fit$df.null-summary_fit$df.residual
    
    aic_value[[i]] <- AIC(fit)
    
    
  }
  
  # Load the mitools package for pooling
  
  # Combine estimates and covariance matrices into 'imputationResult' object
  pooled_results <- MIcombine(estimates_list,vcov_list) 
  
  sum_pooled<-summary(pooled_results)
  sum_pooled_speeches<-sum_pooled[rownames(sum_pooled)=="std_speeches_per_year",]
  
  # Relative Risk and CI
  rr <- exp(sum_pooled_speeches$results)
  rr_se <-  sum_pooled_speeches$se
  rr_ci_lower <- exp(sum_pooled_speeches$results - 1.96 * rr_se)
  rr_ci_upper <- exp(sum_pooled_speeches$results + 1.96 * rr_se)
  
  # p-value
  z_value <- sum_pooled_speeches$results / rr_se
  p_value <- 2 * (1 - pnorm(abs(z_value)))
  
  # Sample size
  sample_size <- nrow(data_clean)
  
  # mean dispersion
  
  dispersion<-mean(unlist(dispersion_list))
  
  dispersion_p<-mean(unlist(dispersion_list_p))
  
  # Return results
  return(list(data.frame(
    Country = country_name,
    mean_speeches=mean_speeches_per_year,
    sd_speeches=sd_speeches_per_year,
    dispersion=dispersion,
    dispersion_p=dispersion_p,
    RR = rr,
    SE_LogRR = rr_se,
    CI_Lower = rr_ci_lower,
    CI_Upper = rr_ci_upper,
    Z = z_value,
    P_Value = p_value,
    N = sample_size,
    mean_aic=mean(unlist(aic_value)),
    model_params=model_df[[1]],
    mean_chisq=mean(unlist(model_chisq)),
    chisq_p_value=pval_to_stars(
      mean(pchisq(unlist(model_chisq),model_df[[1]],lower.tail = F))
    )
  ),sum_pooled)
  )
}

# Estimate relative risks for each country
rr_results <- bind_rows(
  estimate_relative_risk(data=aus, country_name="Australia")[[1]],
  estimate_relative_risk(data=can, country_name="Canada")[[1]],
  estimate_relative_risk(data=ire, country_name="Ireland")[[1]],
  estimate_relative_risk(data=gbr, country_name="UK")[[1]]
)

rr_pooled_models <- list(
  estimate_relative_risk(aus, "Australia")[[2]],
  estimate_relative_risk(can, "Canada")[[2]],
  estimate_relative_risk(ire, "Ireland")[[2]],
  estimate_relative_risk(gbr, "UK")[[2]]
)

rr_results_pw <- estimate_relative_risk(data=can_post_war, country_name="Canada")



# output table for comparative results

# Function to map coefficient names to labels and filter out unmatched coefficients
map_coefficients <- function(df, label_map) {
  df$Label <- label_map[rownames(df)] # Map coefficient names to labels
  df <- df[!is.na(df$Label), ]  
  # Reorder based on the order of coeficient_labels
  ordered_labels <- names(label_map)[names(label_map) %in% rownames(df)]
  df <- df[match(ordered_labels, rownames(df)), ]
  
  z_values<-df$results/df$se
  p_values <- 2 * (1 - pnorm(abs(z_values)))
  df$pvalstar<- pval_to_stars(p_values)
  # Remove rows with no matching label
  
  df$output_top<-paste0(round(df$results, 3),"$^{",df$pvalstar,"}$")
  df$output_top<-gsub("-","$-$",df$output_top,fixed = T)
  df$output_bottom<-paste0("(", round(df$se,3),")")
  df1<-df|>select(Label,output_top)
  df2<-df|>select(Label,output_bottom)
  df2$Label<-""
  names(df1)[2]<-'output'
  names(df2)[2]<-'output'
  
  combined <- rbind(df1, df2)
  # Create an interlaced index
  interlaced_index <- order(c(seq_len(nrow(df1)), seq_len(nrow(df2))))
  
  # Reorder the combined dataframe based on the interlaced index
  interlaced_df <- combined[interlaced_index, ]
  
  interlaced_df<-interlaced_df|>rownames_to_column()
  
  return(interlaced_df)
}

# Apply the function to each dataframe in the list
mapped <- lapply(rr_pooled_models, map_coefficients, label_map = coef_labels)



mapped_pw <- map_coefficients(rr_results_pw[[2]], label_map = coef_labels)

# goodness of fit stats

rr_results$x2test<-paste0(round(rr_results$mean_chisq, 1), 
                          "$^{",rr_results$chisq_p_value,"}$"
                          )

goodness_of_fit<-rr_results|>select(N, mean_aic,x2test)|>
  mutate(mean_aic=round(mean_aic, 1)
  )

footer_block<-rbind(name=c("N", "Mean AIC", "Likelihood Ratio Test"),
                       goodness_of_fit)

canpw_gf_stats<-rr_results_pw[[1]]

canpw_gf_stats$x2test<-paste0(round(canpw_gf_stats$mean_chisq, 1), 
                          "$^{",canpw_gf_stats$chisq_p_value,"}$"
)
canpw_gf_stats<-canpw_gf_stats|>select(N, mean_aic,x2test)|>
  mutate(mean_aic=round(mean_aic, 1)
  )

canpw_gf_footer_block<-rbind(name=c("N", "Mean AIC", "Likelihood Ratio Test"),
                             canpw_gf_stats)
# footer block

footer_block <- data.frame(
  `Stat` = c("Observations", "Mean AIC", "Likelihood Ratio Test"),
  Australia = goodness_of_fit[1,]|>as.character(),
  Canada = goodness_of_fit[2,]|>as.character(),
  Ireland = goodness_of_fit[3,]|>as.character(),
  `United Kingdom` = goodness_of_fit[4,]|>as.character()
)
names(footer_block)<-c("","Australia" ,"Canada" ,
                           "Ireland","United Kingdom")

footer_block_can_pw <- data.frame(
  `Stat` = c("Observations", "Mean AIC", "Likelihood Ratio Test"),
  `Post-1945 Canada` = canpw_gf_footer_block[2,]|>as.character()
)
names(footer_block_can_pw)<-c("","Post-1945 Canada" )

# View the result
tab_standardised<-mapped[[1]]|>
  left_join(mapped[[2]],by = join_by(rowname))|>
  left_join(mapped[[3]],by = join_by(rowname))|>
  left_join(mapped[[4]],by = join_by(rowname))|>
  select(Label.x,output.x, output.y, output.x.x ,output.y.y )
tab_standardised[is.na(tab_standardised)]<-' '
names(tab_standardised)<-c("","Australia" ,"Canada" ,
                           "Ireland","United Kingdom")


mapped_pw<-mapped_pw|>select(Label, output)
mapped_pw[is.na(mapped_pw)]<-' '
names(mapped_pw)<-c("", "Canada, Post-1945")

#prepping for latex
out_lines<-"\\\\[-1.8ex]\\hline 
\\\\[-1.8ex] 
 & Australia & Canada & Ireland & United Kingdom \\\\ 
\\hline \\\\[-1.8ex] "
for(i in 1:nrow(tab_standardised)){
  line<-paste(paste(tab_standardised[i,], collapse = " & "), " \\\\\n")
  out_lines<-paste0(out_lines,line)
}
out_lines<-paste0(out_lines,"\\midrule\n")
for(i in 1:nrow(footer_block)){
  line<-paste(paste(footer_block[i,], collapse = " & "), " \\\\\n")
  out_lines<-paste0(out_lines,line)
}

out_lines_pw<-"\\\\[-1.8ex]\\hline 
\\\\[-1.8ex] 
 & Canada, Post-1945 \\\\ 
\\hline \\\\[-1.8ex] "
for(i in 1:nrow(mapped_pw)){
  line<-paste(paste(mapped_pw[i,], collapse = " & "), " \\\\\n")
  out_lines_pw<-paste0(out_lines_pw,line)
}

out_lines_pw<-paste0(out_lines_pw,"\\midrule\n")

for(i in 1:nrow(footer_block_can_pw)){
  line<-paste(paste(footer_block_can_pw[i,], collapse = " & "), " \\\\\n")
  out_lines_pw<-paste0(out_lines_pw,line)
}

top_block<-"\\begin{table}[ht!] \\centering 
\\caption{Study 1 --- Comparative Results}
\\label{tbl-poisson}
\\begin{tabular}{@{\\extracolsep{5pt}}lcccc} 
"

top_block_pw<-"\\begin{table}[ht!] \\centering 
\\caption{Post-War Canada Results}
\\label{tbl-canPostWar}
\\begin{tabular}{@{\\extracolsep{5pt}}lc} 
"


bottom_block<-"\\\\[-1.8ex]
Cohort and Party Controls        & Yes  & Yes & Yes & Yes \\\\
\\hline \\\\[-1.8ex] 
\\multicolumn{5}{p{\\dimexpr\\linewidth-2\\tabcolsep-2\\arrayrulewidth}}{Note: All models are modified Poisson regressions with White's (1980) robust standard error estimator. Each column shows summaries of 100 multiple imputations of the analysis data, combined using Rubin's rules (2004). The UK model predicts promotion to both ministerial and shadow ministerial appointments. Standard errors in parentheses, $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001}. \\\\
\\end{tabular}
\\end{table}"

bottom_block_pw<-"\\\\[-1.8ex]
Cohort and Party Controls        & Yes  \\\\
\\hline \\\\[-1.8ex] 
\\multicolumn{2}{p{\\dimexpr\\linewidth-2\\tabcolsep-2\\arrayrulewidth}}{Note: Model is a modified Poisson regressions with White's (1980) robust standard error estimator. The column shows summaries of 100 multiple imputations of the analysis data, combined using Rubin's rules (2004). Standard errors in parentheses, $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001}. \\\\
\\end{tabular}
\\end{table}"

combined_table<-paste0(top_block,out_lines ,bottom_block)

combined_table_pw<-paste0(top_block_pw,out_lines_pw ,bottom_block_pw)

cat(combined_table)
cat(combined_table_pw)

write(combined_table,paste0(here::here(),"/drafts/tables/mi_poisson.tex") )

write(combined_table_pw,paste0(here::here(),"/drafts/tables/mi_poisson_pw.tex") )

# Prepare data for meta-analysis
rr_results <- rr_results %>%
  mutate(
    Variance_LogRR = SE_LogRR^2,
    LogRR = log(RR)
  )

# Meta-analysis
meta_analysis <- rma(
  yi = LogRR,
  vi = Variance_LogRR,
  data = rr_results,
  method = "ML", test='hksj'
)

# Summary
summary(meta_analysis)

# Forest plot


rr_results$Study_Label <- paste0(rr_results$Country, " (N=", rr_results$N, ", m=",
                                 round(rr_results$mean_speeches,0), ", s=",
                                 round(rr_results$sd_speeches,0),")")


forest(
  meta_analysis,
  at = log(c(0.5, 1, 2, 3, 4)),
  atransf = exp,
  xlab = "Relative Risk (RR)",
  slab = rr_results$Study_Label,
  addpred = T
)
text(1,5.4, "Relative Risk [95% CI]", pos = 2, font = 2)



# Funnel plot
funnel_plot<-funnel(meta_analysis, atransf = exp, xlab = "Relative Risk (RR)")

# Egger's test
regtest(meta_analysis, model = "rma")

# Leave-one-out analysis
leave1out_results <- leave1out(meta_analysis)
print(leave1out_results)

## Study 1b: rob. poiss. RR meta analysis (quantities of interest probability) ####

# estimating the standardised effect of log transformed speeches


# Function to estimate relative risk
estimate_relative_risk_25_75 <- function(data, country_name) {
  
  formula<-"promoted_min~log_n_speeches_per_year+staffer+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
  # dataset 
  
  # exception for irish case which has no staffer data
  if (country_name=="Ireland"){
    
    formula<-"promoted_min~log_n_speeches_per_year+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
    
    data_clean<- model_set_ire_rr(data)|>
      mutate( 
        n_speeches_per_year=(n_speeches/(as.numeric(term_length+1)/365)),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-mean(data_clean$n_speeches_per_year) 
    sd_speeches_per_year<-sd(data_clean$n_speeches_per_year) 
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  if(country_name=="UK"){
    
    formula<-"promoted_front~log_n_speeches_per_year+staffer+
    elite_uni+elite_school+Female+age_entry+
    log(term_length+1)+session+party"
    
    data_clean<- model_set_gbr_rr(data)|>
      mutate( 
        n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
    sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }else{
    # dataset and model for other countries
    data_clean<- model_set_rr(data)|>
      mutate( 
        n_speeches_per_year=(n_speeches/(as.numeric(term_length+1)/365)),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    # saving the mean and sd speeches per year
    mean_speeches_per_year<-mean(data_clean$n_speeches_per_year) 
    sd_speeches_per_year<-sd(data_clean$n_speeches_per_year) 
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  
  
  
  
  # iterating over imputed models
  
  # Initialize lists to store results
  estimates_list <- list()
  vcov_list <- list()
  dispersion_list<-list()
  dispersion_list_p<-list()
  
  
  # Loop over each imputed dataset
  for (i in 1:imp_data$m) {
    # Complete the ith imputed dataset
    imputed_dataset <- complete(imp_data, action = i)
    
    # Fit the linear model
    fit <- glm(formula, 
               family=poisson(link='log'),
               data = imputed_dataset)
    
    # Calculate robust covariance matrix (HC3 is generally recommended)
    robust_cov <- vcovHC(fit, type = "HC0")
    
    # Extract coefficients
    estimates_list[[i]] <- coef(fit)
    
    # Store the robust covariance matrix
    vcov_list[[i]] <- robust_cov
    
    # testing overdispersion
    
    dispersion_list[[i]] <- AER::dispersiontest(fit)$estimate
    dispersion_list_p[[i]] <- AER::dispersiontest(fit)$p.value
    
  }
  
  # Load the mitools package for pooling
  
  # Combine estimates and covariance matrices into 'pooled_results' object
  pooled_results <- MIcombine(estimates_list,vcov_list) 
  sum_pooled<-summary(pooled_results)
  sum_pooled_speeches<-sum_pooled[rownames(sum_pooled)=="log_n_speeches_per_year",]
  
  # calculate points 
  
  z1<- quantile(data_clean$log_n_speeches_per_year, 0.25, na.rm = TRUE)
  
  z2<- quantile(data_clean$log_n_speeches_per_year, 0.75, na.rm = TRUE)
  
  delta<-as.numeric(z2-z1)
  
  # Relative Risk and CI
  rr <- exp(sum_pooled_speeches$results*delta)
  rr_se <-  sum_pooled_speeches$se*delta
  rr_ci_lower <- exp(sum_pooled_speeches$results*delta - 1.96 * rr_se)
  rr_ci_upper <- exp(sum_pooled_speeches$results*delta + 1.96 * rr_se)
  
  # p-value
  z_value <- sum_pooled_speeches$results*delta / rr_se
  p_value <- 2 * (1 - pnorm(abs(z_value)))
  
  # Sample size
  sample_size <- nrow(data_clean)
  
  # mean dispersion
  
  dispersion<-mean(unlist(dispersion_list))
  
  #mean dispersion P
  
  dispersion_p<-mean(unlist(dispersion_list_p))
  
  # Return results
  return(list(data.frame(
    Country = country_name,
    q25=as.numeric(round(exp(z1),0)),
    q75=as.numeric(round(exp(z2),0)),
    dispersion=dispersion,
    dispersion_p, dispersion_p,
    RR = rr,
    SE_LogRR = rr_se,
    CI_Lower = rr_ci_lower,
    CI_Upper = rr_ci_upper,
    Z = z_value,
    P_Value = p_value,
    N = sample_size
  ), 
  sum_pooled))
}

# Estimate relative risks for each country
rr_results_25_75 <- bind_rows(
  estimate_relative_risk_25_75(aus, "Australia")[[1]],
  estimate_relative_risk_25_75(can, "Canada")[[1]],
  estimate_relative_risk_25_75(ire, "Ireland")[[1]],
  estimate_relative_risk_25_75(gbr, "UK")[[1]]
)

rr_results_25_75_summaries <- list(
  estimate_relative_risk_25_75(aus, "Australia")[[2]],
  estimate_relative_risk_25_75(can, "Canada")[[2]],
  estimate_relative_risk_25_75(ire, "Ireland")[[2]],
  estimate_relative_risk_25_75(gbr, "UK")[[2]]
)


# Prepare data for meta-analysis
rr_results_25_75 <- rr_results_25_75 |>
  mutate(
    Variance_LogRR = SE_LogRR^2,
    LogRR = log(RR)
  )

# Meta-analysis
meta_analysis_25_75 <- rma(
  yi = LogRR,
  vi = Variance_LogRR,
  data = rr_results_25_75,
  method = "REML"
)

# Summary
summary(meta_analysis_25_75)

# Forest plot


rr_results_25_75$Study_Label <- paste0(rr_results_25_75$Country, " (N=", rr_results_25_75$N, ", q25=",
                                       rr_results_25_75$q25, ", q75=",
                                       rr_results_25_75$q75,")")
forest_plot_25_75<-forest(
  meta_analysis_25_75,
  at = log(c(0.5, 1, 2, 3, 4)),
  atransf = exp,
  xlab = "Relative Risk (RR)",
  slab = rr_results_25_75$Study_Label
)

# Funnel plot
funnel_plot_25_75<-funnel(meta_analysis_25_75, atransf = exp, xlab = "Relative Risk (RR)")

# Egger's test
regtest(meta_analysis_25_75, model = "rma")

# Leave-one-out analysis
leave1out_results <- leave1out(meta_analysis_25_75)
print(leave1out_results)


## Study 1c: rob. poiss. RR meta analysis AUS and UK SHADOW AND FRONTBENCH ####

# # model set function 
# model_set_shad_front<-function(dat){
#   out<-dat|>select(session,party,age_entry,staffer, elite_school,elite_uni,Female,
#                    n_speeches, promoted_shad,promoted_front, term_length)
#   return(out)
# }
# 
# estimate_relative_risk_shad_front <- function(data, country_name) {
#   
#   formula<-"promoted_shad~std_speeches_per_year+staffer+
#     elite_uni+elite_school+Female+age_entry+
#     log(term_length+1)+session+party"
#   
#   # dataset 
#   
#   # exception for front bench data
#   if (grepl("Front",country_name)){
#     
#     formula<-"promoted_front~std_speeches_per_year+staffer+
#     elite_uni+elite_school+Female+age_entry+
#     log(term_length+1)+session+party"
#     
#     data_clean<- model_set_shad_front(data)|>
#       mutate( 
#         n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
#         log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
#     
#     data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
#     # saving the mean and sd speeches per year
#     mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
#     sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
#     data_clean<-data_clean|>
#       select(-n_speeches_per_year, -n_speeches, -log_n_speeches_per_year,
#              -promoted_shad)
#     imp_data <- mice(data_clean, m = 100, print=FALSE)
#     
#   }else{
#     # dataset and model for other countries
#     data_clean<- model_set_shad_front(data)|>
#       mutate( 
#         n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
#         log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
#     data_clean$std_speeches_per_year<-scale(data_clean$log_n_speeches_per_year)[,1]
#     # saving the mean and sd speeches per year
#     mean_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:center")
#     sd_speeches_per_year<-scale(data_clean$n_speeches_per_year)|>attr("scaled:scale")
#     data_clean<-data_clean|>
#       select(-n_speeches_per_year, -n_speeches, -log_n_speeches_per_year,
#              -promoted_front)
#     
#     imp_data <- mice(data_clean, m = 100, print=FALSE)
#     
#   }
#   
#   
#   
#   
#   # iterating over imputed models
#   
#   # Initialize lists to store results
#   estimates_list <- list()
#   vcov_list <- list()
#   dispersion_list<-list()
#   
#   # Loop over each imputed dataset
#   for (i in 1:imp_data$m) {
#     # Complete the ith imputed dataset
#     imputed_dataset <- complete(imp_data, action = i)
#     
#     # Fit the linear model
#     fit <- glm(formula, 
#                family=poisson(link='log'),
#                data = imputed_dataset)
#     
#     # Calculate robust covariance matrix (HC3 is generally recommended)
#     robust_cov <- vcovHC(fit, type = "HC0")
#     
#     # Extract coefficients
#     estimates_list[[i]] <- coef(fit)
#     
#     # Store the robust covariance matrix
#     vcov_list[[i]] <- robust_cov
#     
#     # testing overdispersion
#     
#     dispersion_list[[i]] <- AER::dispersiontest(fit)$estimate
#     
#   }
#   
#   # Load the mitools package for pooling
#   
#   # Combine estimates and covariance matrices into 'imputationResult' object
#   pooled_results <- MIcombine(estimates_list,vcov_list) 
#   sum_pooled<-summary(pooled_results)
#   sum_pooled_speeches<-sum_pooled[rownames(sum_pooled)=="std_speeches_per_year",]
#   
#   # Relative Risk and CI
#   rr <- exp(sum_pooled_speeches$results)
#   rr_se <-  sum_pooled_speeches$se
#   rr_ci_lower <- exp(sum_pooled_speeches$results - 1.96 * rr_se)
#   rr_ci_upper <- exp(sum_pooled_speeches$results + 1.96 * rr_se)
#   
#   # p-value
#   z_value <- sum_pooled_speeches$results / rr_se
#   p_value <- 2 * (1 - pnorm(abs(z_value)))
#   
#   # Sample size
#   sample_size <- nrow(data_clean)
#   
#   # mean dispersion
#   
#   dispersion<-mean(unlist(dispersion_list))
#   
#   # Return results
#   return(list(data.frame(
#     Country = country_name,
#     mean_speeches=mean_speeches_per_year,
#     sd_speeches=sd_speeches_per_year,
#     dispersion=dispersion,
#     RR = rr,
#     SE_LogRR = rr_se,
#     CI_Lower = rr_ci_lower,
#     CI_Upper = rr_ci_upper,
#     Z = z_value,
#     P_Value = p_value,
#     N = sample_size
#   ), sum_pooled))
# }
# 
# 
# 
# 
# # Estimate relative risks for each country
# rr_results_shad_front <- bind_rows(
#   estimate_relative_risk_shad_front(aus, "Australia - Frontbench")[[1]],
#   estimate_relative_risk_shad_front(aus, "Australia - Shadow")[[1]],
#   estimate_relative_risk_shad_front(gbr, "UK - Frontbench")[[1]],
#   estimate_relative_risk_shad_front(gbr, "UK- Shadow")[[1]]
# )
# 
# 
# rr_results_shad_front_summaries <- list(
#   estimate_relative_risk_shad_front(aus, "Australia - Frontbench")[[2]],
#   estimate_relative_risk_shad_front(aus, "Australia - Shadow")[[2]],
#   estimate_relative_risk_shad_front(gbr, "UK - Frontbench")[[2]],
#   estimate_relative_risk_shad_front(gbr, "UK- Shadow")[[2]]
# )
# 
# 
# # Prepare data for meta-analysis
# rr_results_shad_front <- rr_results_shad_front |>
#   mutate(
#     Variance_LogRR = SE_LogRR^2,
#     LogRR = log(RR)
#   )
# 
# # Meta-analysis
# meta_analysis_shad_front <- rma(
#   yi = LogRR,
#   vi = Variance_LogRR,
#   data = rr_results_shad_front,
#   method = "REML"
# )
# 
# # Summary
# summary(meta_analysis_shad_front)
# 
# # Forest plot
# 
# 
# rr_results_shad_front$Study_Label <- paste0(rr_results_shad_front$Country, " (N=", rr_results_shad_front$N, ", m=",
#                                             round(rr_results_shad_front$mean_speeches,0), ", s=",
#                                             round(rr_results_shad_front$sd_speeches,0),")")
# 
# 
# forest_plot_shad_front<-forest(
#   meta_analysis_shad_front,
#   at = log(c(0.5, 1, 2, 3, 4)),
#   atransf = exp,
#   xlab = "Relative Risk (RR)",
#   slab = rr_results_shad_front$Study_Label
# )
# 
# # Funnel plot
# funnel_plot_shad_front<-funnel(meta_analysis_shad_front, atransf = exp, xlab = "Relative Risk (RR)")
# 
# # Egger's test
# regtest(meta_analysis_shad_front, model = "rma")
# 
# # Leave-one-out analysis
# leave1out_results <- leave1out(meta_analysis_shad_front)
# print(leave1out_results)
# 


# Study 2: Multinomial Regression with UK Data (MI) ####

# gbr$min_type[is.na(gbr$min_type)]<-"Backbencher"
# gbr$front_type[is.na(gbr$front_type)]<-"Backbencher"
# gbr$shad_type[is.na(gbr$shad_type)]<-"Backbencher"
# 
# gbr$min_type[gbr$min_type=="Outer Ministry"]<-"Minister"
# gbr$front_type[gbr$front_type=="Outer Ministry"]<-"Minister"
# gbr$shad_type[gbr$shad_type=="Outer Ministry"]<-"Minister"
# 
# gbr$min_type[gbr$min_type=="Cabinet"]<-"Minister"
# gbr$front_type[gbr$front_type=="Cabinet"]<-"Minister"
# gbr$shad_type[gbr$shad_type=="Cabinet"]<-"Minister"
# 
# gbr$min_type[gbr$min_type=="Leader"]<-"Minister"
# gbr$front_type[gbr$front_type=="Leader"]<-"Minister"
# gbr$shad_type[gbr$shad_type=="Leader"]<-"Minister"
# 
# 
# gbr$min_type|>table()
# gbr$front_type|>table()
# gbr$shad_type|>table()



# gbr$min_type<-as.factor(gbr$min_type)
# gbr$front_type<-as.factor(gbr$front_type)
# gbr$shad_type<-as.factor(gbr$shad_type)


gbr$promoted_type<-"Backbencher"
gbr$promoted_type[gbr$seniority==1]<-"Whip"
gbr$promoted_type[gbr$seniority>=2]<-"Minister"


### promoted_type ####
mod_set_gbr_min_type<-model_set_gbr_rr(gbr)|>
  bind_cols(gbr|>ungroup()|>select(promoted_type))|>
  select(-promoted_front)|>
  mutate(log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))|>
  select(-n_speeches)|>
  mutate(elite_uni=as.numeric(elite_uni),
         elite_school=as.numeric(elite_school))

mod_set_gbr_min_type$promoted_type<-as.factor(mod_set_gbr_min_type$promoted_type)

mod_set_gbr_min_type$promoted_type|>table()


simplest_multi<-multinom(promoted_type~log_n_speeches_per_year-1, 
                       data=mod_set_gbr_min_type)

simple_multi<-multinom(promoted_type~log_n_speeches_per_year+
            Female+age_entry+session+
            log(term_length+1)+party-1, 
          data=mod_set_gbr_min_type)

full_multi<-multinom(promoted_type~log_n_speeches_per_year+
                         Female+age_entry+staffer+
                       elite_uni+elite_school+session+
                         log(term_length+1)+party-1, 
                       data=mod_set_gbr_min_type)

whips_model<-modelsummary(list('simple'=simplest_multi, 
                  'some controls'=simple_multi,
                  'full controls'=full_multi),
             shape = term ~ response:model)





preds<-ggaverage(simple_multi, terms="log_n_speeches_per_year[all]")



whip_plot<-ggplot(preds, aes(x, predicted ))+ facet_wrap(~response.level)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "grey70") +
  geom_line()+ xlab('ln(Speeches/Year)')+
  theme_minimal() + scale_y_continuous(limits = c(0,1))

whip_plot


# Study 3: Labour market segmentation analysis... ####


# Function to estimate relative risk
estimate_market_segmentation <- function(data, country_name, interaction_term) {
  
  # dataset 
  
  # exception for irish case which has no staffer data
  if (country_name=="Ireland"){
    
    formula<-paste0("promoted_min~log_n_speeches_per_year+
    elite_uni+elite_school+age_entry+Female+
    log(term_length+1)+session+party", "+log_n_speeches_per_year:",interaction_term)
    
    data_clean<- model_set_ire_rr(data)|>
      mutate( 
        n_speeches_per_year=(n_speeches/(as.numeric(term_length+1)/365)),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  } 
  if (country_name=="UK"){
    
    formula<-paste0("promoted_front~log_n_speeches_per_year+
    staffer+elite_uni+elite_school+age_entry+Female+
    log(term_length+1)+session+party", "+log_n_speeches_per_year:",interaction_term)
    
    data_clean<- model_set_gbr_rr(data)|>
      mutate( 
        n_speeches_per_year=n_speeches/(as.numeric(term_length+1)/365),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  } 
  else{
    formula<-paste0("promoted_min~log_n_speeches_per_year+
    staffer+elite_uni+elite_school+age_entry+Female+
    log(term_length+1)+session+party", "+log_n_speeches_per_year:",interaction_term)
    # dataset and model for other countries
    data_clean<- model_set_rr(data)|>
      mutate( 
        n_speeches_per_year=(n_speeches/(as.numeric(term_length+1)/365)),
        log_n_speeches_per_year=log((n_speeches/(as.numeric(term_length+1)/365))+1))
    
    data_clean<-data_clean|>
      select(-n_speeches_per_year, -n_speeches)
    
    imp_data <- mice(data_clean, m = 100, print=FALSE)
    
  }
  
  
  
  # iterating over imputed models
  
  
  logit_models<-list()
  # logit_preds<-list()
  
  for (i in 1:100) {
    print(i)
    imputed_dataset<-complete(imp_data, action = i)
    logit_models[[i]]<-lm(formula, 
                           data = imputed_dataset) 
                           #,family = binomial(link='logit'))
    
    # logit_preds[[i]]<-predict_response(logit_models[[i]], 
    #                                    terms = c('log_n_speeches_per_year', 
    #                                                  interaction_term))
  }
  
  # Load the mitools package for pooling
  
  # Combine estimates and covariance matrices into 'pooled_results' object
  pooled_results <- pool(logit_models) 
  pooled_results
  # Return results
  return(list(bind_cols(country=country_name,summary(pooled_results)|>
                     filter(grepl(interaction_term,term))),
              pooled_results))
}

### Estimate market segmentation for each type ####

set.seed(999)
#### Gender ####


ms_fem_aus<-estimate_market_segmentation(aus, "Australia", "Female")
ms_fem_can<-estimate_market_segmentation(can, "Canada", "Female")
ms_fem_ire<-estimate_market_segmentation(ire, "Ireland", "Female")
ms_fem_gbr<-estimate_market_segmentation(gbr, "UK", "Female")

# summary
market_segmentation_female <- bind_rows(
  ms_fem_aus[[1]],ms_fem_can[[1]],
  ms_fem_ire[[1]],ms_fem_gbr[[1]]
)

market_segmentation_female


Female<-paste0(market_segmentation_female$estimate|>round(3)," (",
               market_segmentation_female$std.error|>round(3), ")")[c(2,4,6,8)]



#### Staffer ####

ms_staff_aus<-estimate_market_segmentation(aus, "Australia", "staffer")
ms_staff_can<-estimate_market_segmentation(can, "Canada", "staffer")
ms_staff_gbr<-estimate_market_segmentation(gbr, "UK", "staffer")

# summary
market_segmentation_staffer <- bind_rows(
  ms_staff_aus[[1]],ms_staff_can[[1]],
  ms_staff_gbr[[1]]
)


market_segmentation_staffer



Staffer<-paste0(market_segmentation_staffer$estimate|>round(3)," (",
            market_segmentation_staffer$std.error|>round(3), ")")[c(2,4,8,6)]

#### Elite Uni ####


ms_uni_aus<-estimate_market_segmentation(aus, "Australia", "elite_uni")
ms_uni_can<-estimate_market_segmentation(can, "Canada", "elite_uni")
ms_uni_ire<-estimate_market_segmentation(ire, "Ireland", "elite_uni")
ms_uni_gbr<-estimate_market_segmentation(gbr, "UK", "elite_uni")

# summary
market_segmentation_elite_uni <- bind_rows(
  ms_uni_aus[[1]],ms_uni_can[[1]],
  ms_uni_ire[[1]],ms_uni_gbr[[1]]
)


market_segmentation_elite_uni

Uni<-paste0(market_segmentation_elite_uni$estimate|>round(3)," (",
            market_segmentation_elite_uni$std.error|>round(3), ")")[c(2,4,6,8)]
#### Elite School ####

ms_school_aus<-estimate_market_segmentation(aus, "Australia", "elite_school")
ms_school_can<-estimate_market_segmentation(can, "Canada", "elite_school")
ms_school_ire<-estimate_market_segmentation(ire, "Ireland", "elite_school")
ms_school_gbr<-estimate_market_segmentation(gbr, "UK", "elite_school")

# summary
market_segmentation_elite_school <- bind_rows(
  ms_school_aus[[1]],ms_school_can[[1]],
  ms_school_ire[[1]],ms_school_gbr[[1]]
)

market_segmentation_elite_school

School<-paste0(market_segmentation_elite_school$estimate|>round(3)," (",
            market_segmentation_elite_school$std.error|>round(3), ")")[c(2,4,6,8)]
#### Age Entry ####

ms_age_aus<-estimate_market_segmentation(aus, "Australia", "age_entry")
ms_age_can<-estimate_market_segmentation(can, "Canada", "age_entry")
ms_age_ire<-estimate_market_segmentation(ire, "Ireland", "age_entry")
ms_age_gbr<-estimate_market_segmentation(gbr, "UK", "age_entry")

# summary
market_segmentation_age_entry <- bind_rows(
  ms_age_aus[[1]],ms_age_can[[1]],
  ms_age_ire[[1]],ms_age_gbr[[1]]
)

market_segmentation_age_entry

market_segmentation_age_entry$significant<-market_segmentation_age_entry$p.value<0.05

Age<-paste0(market_segmentation_age_entry$estimate|>round(3)," (",
      market_segmentation_age_entry$std.error|>round(3), ")")[c(2,4,6,8)]



ints<-bind_cols(Female=Female, Staffer=Staffer, Uni=Uni, School=School, Age=Age)|>
  t()|>
  as.data.frame() 

names(ints)<-c('Australia', 'Canada',  
                          'Ireland','United Kingdom')

interactions_tab<-flextable(ints|>rownames_to_column(" "))|>
  align(j=2:5,align='center', part='all')|>
  bold(i=5, j=4)|>
  add_footer_lines("Note: Each cell shows the coeficient and standard error (in parentheses) of the interaction term indicated in the column and row names. Significant coefficients are highlighted in bold. All interactions are two-way interactions between the indicated term and logged speeches per year. Results for each cell are taken from 100 pooled linear probability models via multiple imputation. The number of observations for each country are: Australia: 217, Canada: 2,251, Ireland: 589, United Kingdom: 1,467. Explanatory variables for all models were: staffer, elite university, elite school, age at entry, gender, log of first term length, parliamentary term at entry, and political party. Staffer was excluded from the Irish case due to lack of data. Ministerial selection in the United Kingdom includes promotion to both ministerial and shadow ministerial appointments.")

saveRDS(interactions_tab,paste0(here::here(),"/drafts/tables/interactions_tab.rds") )


# Table 2 missingness

missing_aus<-rr_pooled_models[[1]][3:5,5]
missing_can<-rr_pooled_models[[2]][3:5,5]
missing_ire<-c(NA,rr_pooled_models[[3]][3:4,5])
missing_gbr<-rr_pooled_models[[4]][3:5,5]
`Control Variable`<-c("Staffer", "Elite university", "Elite school")

missingness<-bind_cols(`Control Variable`,missing_aus,missing_can,missing_ire,missing_gbr)
names(missingness)<-c("Control Variable", "Australia","Canada","Ireland","United Kingdom")
missingness
# save image ####
save.image("drafts/tables/analysis.rds")
