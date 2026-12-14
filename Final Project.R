#######################################################################################
#Date: 12/14/2026
#Name: Josh Kirschner
#######################################################################################
rm(list = ls())

library(tidyverse)
library(janitor)
library(dplyr)
library(readxl)
library(graphics)
library(openxlsx)
library(lubridate)
library(sf)
library(httr2)
library(jsonlite)
library(networkD3)
library(scales)
library(htmlwidgets)
#######################################################################################
#1. Import and Clean Pluto CSV
#######################################################################################
#A class A multiple dwelling, as such term is defined in section 27-2004, 
#with 4 or more dwelling units

pluto <-read_csv("pluto_26v3.csv") %>%
  clean_names()
#Obs: 858,312

pluto_temp <- pluto %>%
  select(borough, block, lot, bct2020, latitude, longitude, cd, bldgclass, unitsres, ownername, assesstot) %>%
  mutate(borough_int = case_when( borough == "MN" ~ 1,
                                  borough == "BX" ~ 2,
                                  borough == "BK" ~ 3,
                                  borough == "QN" ~ 4,
                                  borough == "SI" ~ 5)) %>%
  select(-borough) %>%
  
  mutate(building_type = substr(bldgclass, 1, 1)) %>%
  mutate(residential_lot = ifelse(building_type %in%c ("A", "B", "C","D","S"), 1,0)) %>% 
  mutate(block_str = as.character(block),
         lot_str = as.character(lot),
         block_len = nchar(block_str),
         lot_len = nchar(lot_str),
         block_str = case_when(block_len ==1 ~ paste0("0000",block_str),
                               block_len ==2 ~ paste0("000",block_str),
                               block_len ==3 ~ paste0("00",block_str),
                               block_len ==4 ~ paste0("0",block_str),
                               block_len ==5 ~ block_str),
         lot_str = case_when(lot_len ==1 ~ paste0("000",lot_str),
                             lot_len ==2 ~ paste0("00",lot_str),
                             lot_len ==3 ~ paste0("0",lot_str),
                             lot_len ==4 ~ lot_str),
         lot_len = nchar(lot_str),
         block_len = nchar(block_str),
         borough_str = as.character(borough_int),
         bbl_str = paste0(borough_str,block_str, lot_str),
         bbl = as.double(bbl_str),
         b_block = paste0(borough_str,block_str)
  ) %>%
  select(-block_len, -lot_len, -bldgclass)

pluto_residential <- pluto_temp %>%
  filter(residential_lot ==1)
#Obs: 750,073 
 
pluto_clean <- pluto_residential %>%
  filter(unitsres >=4)
#Obs: 86,112

pluto_clean_6_plus <- pluto_residential %>%
  filter(unitsres >=6)
#Obs: 60,307
#######################################################################################
#2. Import and Clean Alternate Enforcement
#######################################################################################
#Participates in the alternative enforcement program set forth in section 27-2153
#and has done so for at least 1 year
alternate_enforcement <- read_csv("https://data.cityofnewyork.us/api/v3/views/hcir-3275/query.csv") %>%
  clean_names() 

alternate_enforcement_qualified <- alternate_enforcement %>%
  filter(current_status == "AEP Active") %>%
  mutate(at_least_a_year = ifelse(aep_start_date<='2025-12-01 ',1,0))  %>%
  filter(at_least_a_year ==1) 
#######################################################################################
#3. Import and Property Charge Balance Data to Estimate Tax Lien
#######################################################################################
##COPA Criteria:
#Has been determined by the commissioner, pursuant to section 11-401.1, to be a 
  #distressed property subject to an in rem foreclosure action
##Section 11-401
#Any parcel of class one or class two real property that is subject to a tax lien
  #or liens that result from an environmental control board judgment against the owner
  #of such parcel for a building code violation with a lien or liens to value ratio, 
  #as determined by the commissioner of finance, equal to or greater than 25 percent or
  #any parcel of class one or class two real property that is subject to a tax lien or 
  #liens with a lien or liens to value ratio
##NOTE: Additional criteria in place to include buildings with liens of 15% and 
  #additional housing violations. For the purpose of this analysis, the uniform
  #25% is used instead.
  #This calculation is made once the data is merged to the pluto data since num units 
  #is required. 
outstanding_charges <- read_csv("dof_pcb_charges_2026.csv")
outstanding_charges_clean <- outstanding_charges %>%
  group_by(bbl) %>%
  summarize(total_delinquency = sum(sum_bal))


url <- "https://data.cityofnewyork.us/api/v3/views/8y4t-faws/query.csv"
app_token <- "Gx4AGclCb6tmhhZMz94BcwJyr"
response <- request(url) %>%
  req_headers(
    "X-App-Token" = app_token
  ) %>%
  req_body_json(list(
    query = paste0("SELECT parid, boro, year, finmkttot, finacttot, fintaxclass ",
                   "WHERE fintaxclass = '2' ",
                   "and year = '2026'")
  )) %>%
  req_perform()

property_taxes <- read_csv(I(resp_body_string(response))) %>%
  mutate(bbl = substr(parid, 1,10),
         count = nchar(bbl),
         bbl = as.double(bbl))

##NOTE: Observations that are in outstanding charges but not property taxes
  #are likely building types outside the scope of this work.
  #Class 2 properties are residential buildings with 4+ units
outstanding_charges_clean_tax <-inner_join(outstanding_charges_clean,property_taxes, by = join_by(bbl)) %>%
  filter(finmkttot >0)

outstanding_charges_clean_ratio <- outstanding_charges_clean_tax %>%
  mutate(lien_share_value = 100*(total_delinquency/finmkttot),
         lien = ifelse(lien_share_value >=25, 1, 0)) %>%
  select(bbl, total_delinquency, finmkttot,finacttot, lien_share_value,lien) 

distressed_properties <- outstanding_charges_clean_ratio %>%
  filter(lien == 1)
#######################################################################################
#4. Import and Clean Underlying Conditions Data
#######################################################################################
#Is subject to an order to correct any underlying condition pursuant to subdivision c
  #of section 27-2091, and has been so subjected for at least 1 year
underlying_conditions <- read_csv("https://data.cityofnewyork.us/api/v3/views/xpbf-ithr/query.csv") %>%
  clean_names()

underlying_conditions_qualified <- underlying_conditions %>%
  filter(current_status == "Active") %>%
  mutate(at_least_a_year = ifelse(order_issue_date<='2025-12-01',1,0)) %>%
  filter(at_least_a_year ==1)
#######################################################################################
#5. Import HPD Violation Data and Aggregate
#######################################################################################
#Has a violation annual daily average equal to or greater than 3;
  #The term “subject violation” means a hazardous or immediately 
  #hazardous violation of the housing maintenance code that has
  #been open for more than 60 days with a deadline for certification
  #of correction within the preceding 3 years.
  #The term “violation annual daily average” means a covered property’s
  #violation daily average, as of the preceding June first.
  #Violation daily average. The term “violation daily average” means the
  #quotient that is calculated by dividing the sum of the number of subject
  #violations open against a covered property each day during the prior 365
  #days by 365, then further divided by the number of dwelling units in the property.

#for(i in 1:5){
#  print(i)  
  
#  url <- "https://data.cityofnewyork.us/api/v3/views/wvxf-dwi5/query.csv"
#  app_token <- "APzIcDO275t638geBdh1nAvRz"
#  response <- request(url) %>%
#   req_headers(
#      "X-App-Token" = app_token
#    ) %>%
#   req_body_json(list(
#      query = paste0("SELECT class, inspectiondate, novissueddate, originalcertifybydate, newcertifybydate, violationstatus,currentstatus, currentstatusdate, boroid, block, lot, violationid ",
#                     "WHERE (class = 'B' or class = 'C')",
#                     "and  boroid = '",i,"'")
#    )) %>%
#    req_perform()
#  
# hpd_violations_temp <- read_csv(I(resp_body_string(response))) %>%
#    mutate(period_start = as.Date('2025-06-01'),
#           period_end = as.Date('2026-05-30'),
#           currentstatusdate = as.Date(currentstatusdate),
#          inspectiondate = as.Date(inspectiondate)) %>%
#    filter(!(is.na(as.Date(originalcertifybydate)) & is.na(as.Date(newcertifybydate)))) %>%
#    group_by(violationid) %>%      
#    mutate(latest_certify_by = max(originalcertifybydate,newcertifybydate, na.rm = TRUE)) %>%
#    ungroup()
#  
#  hpd_violations_closed_temp <- hpd_violations_temp %>%
#    mutate(length_open = currentstatusdate - inspectiondate +1) %>%
#   filter(violationstatus == "Close", #dismissed and closed are not treated separately in the status column 
#           currentstatusdate >=period_start, #violation was ever open during the period
#           length_open > 60, #the violation was open for more than 60 days
#           latest_certify_by >= '2022-06-01' #the certify by date was in the three preceding years
#    ) %>%
#    mutate(num_days_in_violation = case_when(
#      (currentstatusdate <= period_end & inspectiondate <period_start) ~ currentstatusdate - period_start + 1,  #starts before the period and ends within the period
#      (currentstatusdate <= period_end & inspectiondate >= period_start) ~ currentstatusdate - inspectiondate + 1, #starts within and the period and ends within the period
#      (currentstatusdate > period_end & inspectiondate >= period_start) ~ period_end - inspectiondate +1, #starts within the period and ends after the period
#      (currentstatusdate > period_end & inspectiondate < period_start) ~ period_end - period_start + 1
#    )
#   ) %>%
#    relocate(violationid, inspectiondate, latest_certify_by, currentstatus, currentstatusdate, period_start, period_end,length_open, num_days_in_violation)
# 
#  hpd_violations_open_temp <- hpd_violations_temp %>%
#    mutate(length_open = period_end - inspectiondate + 1) %>%
#    filter(violationstatus == "Open", #considering all status's as open
#           inspectiondate <= period_end, #violations were not opened after the period ended
#          length_open >60, #the violation was open for more than 60 days (started at least 60 days before end of period)
#           latest_certify_by >= '2022-06-01' #the certify by date was in the three preceding years
#   ) %>%
#    mutate(num_days_in_violation = case_when(
#      (inspectiondate <= period_start) ~ period_end - period_start + 1, #starts before the period starts
#      (inspectiondate > period_start) ~ period_end - inspectiondate + 1 #starts after the period starts
#    )
#    
#    ) %>%
#    relocate(violationid, inspectiondate, latest_certify_by, currentstatus, currentstatusdate, period_start, period_end,length_open, num_days_in_violation)
#  
#  hpd_violations_all_temp <- bind_rows(hpd_violations_open_temp, hpd_violations_closed_temp) %>%
#    mutate(num_days_in_violation = as.numeric(num_days_in_violation),
#           block_str = as.character(block),
#          lot_str = as.character(lot),
#          block_len = nchar(block_str),
#           lot_len = nchar(lot_str),
#           block_str = case_when(block_len ==1 ~ paste0("0000",block_str),
#                                 block_len ==2 ~ paste0("000",block_str),
#                                 block_len ==3 ~ paste0("00",block_str),
#                                 block_len ==4 ~ paste0("0",block_str),
#                                block_len ==5 ~ block_str),
#           lot_str = case_when(lot_len ==1 ~ paste0("000",lot_str),
#                               lot_len ==2 ~ paste0("00",lot_str),
#                               lot_len ==3 ~ paste0("0",lot_str),
#                               lot_len ==4 ~ lot_str),
#           boro_str = as.character(boroid),
#           bbl_str = paste0(boro_str,block_str, lot_str))
  
#  hpd_violations_days_per_building_temp <- hpd_violations_all_temp %>%
#    group_by(bbl_str) %>%
#    summarize(total_violation_dates = sum(num_days_in_violation)) %>%
#    mutate(violations_per_day_per_building = total_violation_dates/365)
#  
# hpd_violations_days_per_building_filtered_temp <- hpd_violations_days_per_building_temp %>%
#    filter(violations_per_day_per_building>=3)
  #The data still must be divided by the number of units in the building to arrive at the bill's metric. That can only be done once we merge to Pluto.
  #We have removed observations already below 3 since we know dividing by the number of units will further reduce the value, so we know these observations already will be exlcuded
#  assign(paste0("hpd_violations_days_per_building_filtered_",i),hpd_violations_days_per_building_filtered_temp)
#}


#hpd_violations_days_per_building_filtered_all <- bind_rows(hpd_violations_days_per_building_filtered_1,hpd_violations_days_per_building_filtered_2,hpd_violations_days_per_building_filtered_3,hpd_violations_days_per_building_filtered_4,hpd_violations_days_per_building_filtered_5)
#write_csv(hpd_violations_days_per_building_filtered_all,"hpd_violations_days_per_building_filtered_all")

hpd_violations <- read_csv("hpd_violations_days_per_building_filtered_all") %>%
  mutate(bbl=as.double(bbl_str))
#######################################################################################
#6.a. Import and Clean No Harassment Data
#######################################################################################
#Has been denied a certification of no harassment by the department within
#the preceding year and there has been no cure
##NOTE: this data is not readily available as a consolidated dataset
  #the only available data is from the set of buildings in the pilot program

no_harassment_pilot <- read_csv("https://data.cityofnewyork.us/api/v3/views/bzxi-2tsw/query.csv")  %>%
  clean_names()

no_harassment_pilot_denied <- no_harassment_pilot %>%
  filter(date_added >= as.POSIXct('2025-09-25') & harassment_finding == "Yes") #Evidence of harrassment has been determined and therefore a certification would be denied
#######################################################################################
#6.b. Import and Affordable Housing Data
#######################################################################################
# A building with no more than 100 dwelling units that is subject to an affordability restriction.
#The term “affordability restriction” means an income-based occupancy restriction
  #required by a regulatory agreement entered into with, and managed by the department,
  #provided that such term does not include an income-based occupancy restriction imposed
  #pursuant to section 421-a of the real property tax law.

affordable_housing <- read_csv("FC_SHD_bbl_analysis_2026-05-05.csv") %>%
  select(bbl,contains("unit"), contains("inc_tar"), contains("421"), contains("nycha")) %>%
  clean_names()
  
affordable_housing_clean <- affordable_housing %>%
  filter(prog_421a == 0 & prog_421a_aff == 0 & data_nycha == 0) %>%
  group_by(bbl) %>%
  mutate(inc_tar_units = sum(inc_tar_units_0bed, inc_tar_units_1bed, 
                             inc_tar_units_2bed, inc_tar_units_3bed, 
                             inc_tar_units_4bed, na.rm = TRUE)) %>%
  select(bbl,res_units,inc_tar_units,inc_tar_info)

affordable_housing_eligible <- affordable_housing_clean %>%
  filter((inc_tar_units <=100 & inc_tar_info == "Breakdown available") |
           (inc_tar_info == "Information unavailable" & res_units <=100)) %>%
  mutate(inc_tar_units = ifelse(inc_tar_info == "Information unavailable",NA,inc_tar_units))
#######################################################################################
#7. Assemble Datasets
#######################################################################################
#In this section, we merge each criteria dataset iteratively to the pluto_clean data
##NOTE: As a sanity check, I merge each criteria to the pluto raw data to confirm the 
  #BBLs are accurate and any differences are from the pluto cleaning process

##NOTE: In each iteration, I will compile a list of observations that do not qualify
  #in order to identify which steps are most restrictive 
#######################################################################################
#7.a Pluto to Alternative Enforcement
#######################################################################################
criteria_1_2 <- left_join(pluto_clean, alternate_enforcement_qualified,by = join_by(bbl)) %>%
                mutate(alternative_enforcement = ifelse(is.na(at_least_a_year),0,1)) %>%
                 select(bbl, cd, bct2020,  building_type,unitsres,alternative_enforcement) 
#######################################################################################
#7.b Pluto/Alternative Enforcement to Tax Lien
#######################################################################################
criteria_1_3 <- left_join(criteria_1_2,distressed_properties, by = join_by(bbl)) %>%
                mutate(distressed = ifelse(is.na(lien),0,1)) %>%
                select(bbl, cd, bct2020, building_type,unitsres,alternative_enforcement,distressed) 
#######################################################################################
#7.c Pluto/Alternative Enforcement/Tax Lien to Underlying Conditions
#######################################################################################
criteria_1_4 <-left_join(criteria_1_3,underlying_conditions_qualified, by = join_by(bbl)) %>%
  mutate(underlying_conditions = ifelse(is.na(at_least_a_year),0,1)) %>%
  select(bbl,cd,bct2020, building_type,unitsres, alternative_enforcement,distressed,underlying_conditions) 
#######################################################################################
#7.d Pluto/Alternative Enforcement/Tax Lien/Underlying Conditions to Violations
#######################################################################################
criteria_1_5 <-left_join(criteria_1_4,hpd_violations, by = join_by(bbl)) %>%
  mutate(violations_per_day_per_unit = violations_per_day_per_building/unitsres,
    hpd_violations = ifelse(violations_per_day_per_unit>3 & !is.na(violations_per_day_per_unit),1,0)) %>%
  select(bbl,cd,bct2020, building_type,unitsres, violations_per_day_per_unit,
         alternative_enforcement,distressed,underlying_conditions,hpd_violations) 
#######################################################################################
#7.d Pluto/Alternative Enforcement/Tax Lien/Underlying Conditions/Violations to CONH
#######################################################################################
criteria_1_6 <-left_join(criteria_1_5,no_harassment_pilot_denied, by = join_by(bbl)) %>%
  mutate(conh_denied = ifelse(is.na(harassment_finding),0,1)) %>%
  select(bbl,cd,bct2020, building_type,unitsres, violations_per_day_per_unit,
         alternative_enforcement,distressed,underlying_conditions,hpd_violations,conh_denied) 
#######################################################################################
#7.e Pluto/Alternative Enforcement/Tax Lien/Underlying Conditions/Violations/COHN to Affordability
#######################################################################################
criteria_1_7 <-left_join(criteria_1_6,affordable_housing_eligible, by = join_by(bbl)) %>%
  mutate(affordable_eligible = ifelse(is.na(inc_tar_info),0,1)) %>%
  select(bbl,cd, bct2020, building_type,unitsres, violations_per_day_per_unit,
         alternative_enforcement,distressed,underlying_conditions,hpd_violations,conh_denied,affordable_eligible) 
#######################################################################################
#8. Summary Stats
#######################################################################################
criteria_1_7_summary <- criteria_1_7 %>%
  mutate(num_criteria_met = alternative_enforcement + distressed + underlying_conditions + hpd_violations + conh_denied + affordable_eligible,
         eligible = ifelse(num_criteria_met>0,1,0)) 

criteria_1_7_summary_one_criteria <- criteria_1_7_summary %>%
  filter(num_criteria_met ==1) %>%
  mutate(alternative_enforcement = sum(alternative_enforcement),
         distressed = sum(distressed),
         underlying_conditions = sum(underlying_conditions),
         hpd_violations = sum(hpd_violations),
         conh_denied = sum(conh_denied),
         affordable_eligible = sum(affordable_eligible)) %>%
summarize(alternative_enforcement = max(alternative_enforcement),
          distressed = max(distressed),
          underlying_conditions = max(underlying_conditions),
          hpd_violations = max(hpd_violations),
          conh_denied = max(conh_denied),
          affordable_eligible = max(affordable_eligible))

criteria_1_7_summary_two_criteria <- criteria_1_7_summary %>%
  filter(num_criteria_met ==2) %>%
  mutate(alternative_enforcement = sum(alternative_enforcement),
         distressed = sum(distressed),
         underlying_conditions = sum(underlying_conditions),
         hpd_violations = sum(hpd_violations),
         conh_denied = sum(conh_denied),
         affordable_eligible = sum(affordable_eligible))

#Level of Overlap
summary_of_eligibility_by_num_criteria <- criteria_1_7_summary %>%
  filter(eligible ==1) %>%
  group_by(num_criteria_met) %>%
  summarize(total_properties = sum(eligible),
            total_units = sum(unitsres))

summary_of_eligibility_by_num_criteria_by_cd <- criteria_1_7_summary %>%
  filter(eligible == 1) %>%
  group_by(cd) %>%
  summarize(total_properties = sum(eligible),
            total_units = sum(unitsres)) %>%
  mutate(boro = substr(as.character(cd),1,1),
         Borough = case_when(
                   boro == 1 ~ "Manhattan",
                   boro == 2 ~ "The Bronx",
                   boro == 3 ~ "Brooklyn",
                   boro == 4 ~ "Queens",
                   boro == 5 ~ "Staten Island"
                 )
  )

summary_of_eligibility_by_num_criteria_by_tract <- criteria_1_7_summary %>%
  filter(eligible == 1) %>%
  group_by(bct2020) %>%
  summarize(total_properties = sum(eligible),
            total_units = sum(unitsres),
            alternative_enforcement = sum(alternative_enforcement),
            distressed = sum(distressed),
            underlying_conditions = sum(underlying_conditions),
            hpd_violations = sum(hpd_violations),
            conh_denied = sum(conh_denied),
            affordable_eligible = sum(affordable_eligible)) %>%
  mutate(boro = substr(as.character(bct2020),1,1),
         Borough = case_when(
                             boro == 1 ~ "Manhattan",
                             boro == 2 ~ "The Bronx",
                             boro == 3 ~ "Brooklyn",
                             boro == 4 ~ "Queens",
                             boro == 5 ~ "Staten Island"
                           )
  )

#Qualifying Properties by Category
summary_type_of_eligibility <- criteria_1_7_summary %>%
  mutate(non_eligible = ifelse(num_criteria_met==0,1,0),
         num_prop_alternative_enforcement = sum(alternative_enforcement),
         num_prop_distressed = sum(distressed), 
         num_prop_underlying_conditions = sum(underlying_conditions),   
         num_prop_hpd_violations = sum(hpd_violations),
         num_prop_conh_denied = sum(conh_denied),
         num_prop_affordable_eligible = sum(affordable_eligible),
  ) %>%
  summarize(num_eligible = sum(eligible),
            num_non_eligible = sum(non_eligible),
            num_prop_alternative_enforcement = mean(num_prop_alternative_enforcement),
            num_prop_distressed = mean(num_prop_distressed),
            num_prop_underlying_conditions = mean(num_prop_underlying_conditions),
            num_prop_hpd_violations = mean(num_prop_hpd_violations),
            num_prop_conh_denied = mean(num_prop_conh_denied),
            num_prop_affordable_eligible = mean(num_prop_affordable_eligible)) 
#######################################################################################
#9. Sankey Network
#######################################################################################
A <- paste0("Properties with 4+ units ", "(86,109)")
B <- paste0("Eligible Properties ","(",prettyNum(summary_type_of_eligibility$num_eligible,big.mark = ","),")")
C <- paste0("Non-Eligible Properties ","(",prettyNum(summary_type_of_eligibility$num_non_eligible,big.mark = ","),")")
D <- paste0("No More Than 100 Affordable Units ","(",prettyNum(summary_type_of_eligibility$num_prop_affordable_eligible,big.mark = ","),")")
E <- paste0("3+ HPD Violations Per Days ","(",prettyNum(summary_type_of_eligibility$num_prop_hpd_violations,big.mark = ","),")")
F <- paste0("Alternative Enforcement Program ","(",prettyNum(summary_type_of_eligibility$num_prop_alternative_enforcement,big.mark = ","),")")
G <- paste0("In Rem Foreclosure ","(",prettyNum(summary_type_of_eligibility$num_prop_distressed,big.mark = ","),")")
H <- paste0("Underlying Conditions Program ","(",prettyNum(summary_type_of_eligibility$num_prop_underlying_conditions,big.mark = ","),")")
I <- paste0("Certificate of No Harassment Denied ","(",prettyNum(summary_type_of_eligibility$num_prop_conh_denied,big.mark = ","),")")

links <- data.frame(
  source = c(A,A,B,B,B,B,B,B),
  target = c(B,C,D,E,F,G,H,I),
  value = c(
            summary_type_of_eligibility$num_eligible, 
            summary_type_of_eligibility$num_non_eligible, 
            summary_type_of_eligibility$num_prop_affordable_eligible,
            summary_type_of_eligibility$num_prop_hpd_violations,
            summary_type_of_eligibility$num_prop_alternative_enforcement,
            summary_type_of_eligibility$num_prop_distressed,
            summary_type_of_eligibility$num_prop_underlying_conditions,
            summary_type_of_eligibility$num_prop_conh_denied
  )
)

nodes <- data.frame(
  name=c(as.character(links$source), 
         as.character(links$target)) %>% unique()
)

links$IDsource <- match(links$source, nodes$name)-1 
links$IDtarget <- match(links$target, nodes$name)-1

nodes$group <- as.factor(c("a","a","b","a","a","a","a","a","a"))

my_color <- 'd3.scaleOrdinal() .domain(["a", "b"]) .range(["steelblue", "#69b3a2"])'

p <- sankeyNetwork(Links = links, Nodes = nodes,
                   Source = "IDsource", Target = "IDtarget",
                   Value = "value", NodeID = "name", 
                   sinksRight=FALSE,
                   colourScale=my_color, NodeGroup="group",
                   fontFamily = "Times New Roman",
                   fontSize = 12)
p
saveWidget(p, file=paste0("sankeyBasic1.html"))
#######################################################################################
#10. Level of Overlap 
#######################################################################################
summary_of_eligibility_by_num_criteria %>%
  ggplot(aes(factor(num_criteria_met),total_properties, label = prettyNum(total_properties,",")))+ 
  geom_col() +
  labs(
    title = "Almost All Eligible Buildings Meet One of Six Qualifying Critiera",
    y = "Number of Eligible Buildings",
    x = "Number of Qualifying Criteria Met"
  ) +
  scale_y_continuous(labels = comma, limits = c(0,12000)) +
  theme_minimal() +
  theme(plot.title = element_text(family = "Times New Roman", face = "bold",size = 12, hjust = 0.4)) +
  theme(axis.line = element_line()) +
  theme(axis.title = element_text (family = "Times New Roman", face = "bold", size = 12)) +
  theme(axis.text = element_text (family = "Times New Roman", color = "black", size = 12)) + 
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(plot.subtitle = element_text(hjust = 0.5)) +
  theme(axis.line = element_line()) +
  coord_cartesian(expand = FALSE) + 
    geom_text(vjust = -0.5, family = "Times New Roman", color = "black" ) 

criteria_1_7_summary_one_criteria %>%
  pivot_longer(cols = everything(),names_to = "criteria",
               values_to = "buildings") %>%
  ggplot(aes(reorder(criteria,-buildings),buildings, label = prettyNum(buildings,",")))+ 
  geom_col() +
  labs(
    title = "Almost All Eligible Buildings Meet One of Six Qualifying Critiera",
    y = "Number of Eligible Buildings",
    x = "Number of Qualifying Criteria Met"
  ) +
  scale_y_continuous(labels = comma, limits = c(0,12000)) +
  theme_minimal() +
  theme(plot.title = element_text(family = "Times New Roman", face = "bold",size = 12, hjust = 0.4)) +
  theme(axis.line = element_line()) +
  theme(axis.title = element_text (family = "Times New Roman", face = "bold", size = 12)) +
  theme(axis.text = element_text (family = "Times New Roman", color = "black", size = 12)) + 
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(plot.subtitle = element_text(hjust = 0.5)) +
  theme(axis.line = element_line()) +
  coord_cartesian(expand = FALSE) + 
  geom_text(vjust = -0.5, family = "Times New Roman", color = "black" ) 
#######################################################################################
#10. Export Datasets to QGIS/Datawrapper
#######################################################################################
#Results by CD
write_csv(summary_of_eligibility_by_num_criteria_by_cd,"summary_of_eligibility_by_num_criteria_by_cd.csv")

pluto_bct <- pluto %>%
  group_by(bct2020) %>%
  summarize(count = n()) %>%
  select(bct2020)

summary_of_eligibility_by_num_criteria_by_tract_total <- full_join(summary_of_eligibility_by_num_criteria_by_tract, pluto_bct, by = join_by(bct2020)) %>%
  select(bct2020, total_properties, total_units, alternative_enforcement, distressed, underlying_conditions, hpd_violations, conh_denied, affordable_eligible) %>%
  mutate(boro = substr(as.character(bct2020),1,1),
         total_properties = ifelse(is.na(total_properties),0,total_properties),
         total_units = ifelse(is.na(total_units),0,total_units),
         alternative_enforcement = ifelse(is.na(alternative_enforcement),0,alternative_enforcement),
         distressed = ifelse(is.na(distressed),0,distressed),
         underlying_conditions = ifelse(is.na(underlying_conditions),0,underlying_conditions),
         hpd_violations = ifelse(is.na(hpd_violations),0,hpd_violations),
         conh_denied = ifelse(is.na(conh_denied),0,conh_denied),
         affordable_eligible = ifelse(is.na(affordable_eligible),0,affordable_eligible),
         bct2020_datawrapper = case_when(
           boro == 1 ~ paste0("061",substr(as.character(bct2020),2,7)),
           boro == 2 ~ paste0("005",substr(as.character(bct2020),2,7)),
           boro == 3 ~ paste0("047",substr(as.character(bct2020),2,7)),
           boro == 4 ~ paste0("081",substr(as.character(bct2020),2,7)),
           boro == 5 ~ paste0("085",substr(as.character(bct2020),2,7))  
         )
)
write_csv(summary_of_eligibility_by_num_criteria_by_tract_total, "summary_of_eligibility_by_num_criteria_by_tract.csv")

#Observations with four qualifying criteria
top_overlapping_buildings <- criteria_1_7_summary %>%
  filter(num_criteria_met >=3)

top_overlapping_buidlings_mapping <- left_join(top_overlapping_buildings, pluto, by = join_by(bbl)) %>%
  select(bbl, building_type, unitsres.x, address,ownername, latitude, longitude,
         violations_per_day_per_unit, alternative_enforcement, distressed, underlying_conditions, hpd_violations, conh_denied, affordable_eligible) %>%
  mutate(alternative_enforcement = ifelse(1,"Yes", "No"),
         distressed = ifelse(1,"Yes", "No"),
         underlying_conditions = ifelse(1,"Yes", "No"),
         hpd_violations = ifelse(1,"Yes", "No"),
         conh_denied = ifelse(1,"Yes", "No"),
         affordable_eligible = ifelse(1,"Yes", "No"))

property_sales <-read_csv("https://data.cityofnewyork.us/api/v3/views/w2pb-icbu/query.csv")%>%
  clean_names() %>%
group_by(bbl) %>%
  mutate(recentpurchase = ifelse(sale_date == max(sale_date),1,0)) %>%
  filter(recentpurchase == 1) %>%
  select(bbl, address, sale_date)

top_overlapping_buidlings_mapping_w_sales <- left_join(top_overlapping_buidlings_mapping,property_sales, by=join_by(bbl))
         
write_csv(top_overlapping_buidlings_mapping_w_sales, "top_offenders.csv")
