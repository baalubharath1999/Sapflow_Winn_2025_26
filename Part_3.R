# 1. Preparation ----------------------------------------------------------
# load required packages

pacman::p_load(tidyverse, janitor, TSstudio, plotly, hrbrthemes, conflicted, readxl)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")


# 2.1 load datasets -------------------------------------------------------


# load time dependent probe correction data
install.packages("readxl")
library("readxl")
library("tidyverse")

probe_correction <- read_excel("data/2025_probe_correction_winn.xlsx") %>% 
  mutate(date = lubridate::ymd(date))
probe_correction %>% 
  names()


# load data of calulcated of sapflow variables

sap_variables <- read_csv("data/plot-inventory/sap_variables.csv") 

unique(sap_variables$ID)


sap_tree_id <- sap_variables %>% 
  fill(plot) %>% 
  unite("tree_id", c(plot, tree_id), sep = "_", remove = F) %>% 
  select(c(species, tree_id, plot, ID)) 


# calculated sap variables will add this dataset later to the main dataset! 
sap_variables_cal <- sap_variables %>% 
  fill(plot) %>% 
  unite("tree_id", c(plot, tree_id), sep = "_", remove = F) 


# just using the standard values
beta_wound_correction <- 1.8905 #B


# read sapflow data
sapflow_comb <- read_csv("outputs/data_sapflow_comb.csv") %>% 
  select(-any_of(c("files","plot", "na")), -contains("temp")) %>% 
  mutate(year = lubridate::year(date))  



date_check <- sapflow_comb %>% 
  group_by(ID, year) %>% 
  summarise(min = min(date),
            max = max(date))



# 3.1 filtering out weird values  --------------------------------------------------------------


sap_filter <- sapflow_comb  %>% 
  
  # filter out PM_g and h, as we didnt receive any data form the sensors.
  filter(!ID %in% c("PM_h_PM")) %>%
  
  
  # issues with PM_i and PM_j, data before 01-07-25: 06pm not available
  
  filter(!c(ID == "PM_i_PM" & date < "2025-07-01")) %>% 
  filter(!c(ID == "PM_j_PM" & date < "2025-07-01")) %>% 
  left_join(sap_tree_id) %>% 
  distinct_all()
  
 
  # too much noise during these period
  #filter(!(ID == "FSPM_A_PM" & 
             #timetk::between_time(timestamp, start_date = "2021-08-11 00:00:00",
                                 # end_date = "2021-12-06 00:00:00"))) %>% 
  # in FSPM plot, the logger was set up only after this date correctly
  # so it only makes sense to use such data
  #filter(!(str_detect(ID, "FSPM") & 
            # timetk::between_time(date, start_date = "2022-01-02",
                                #  end_date = "2022-04-19"))) %>% 
  # filter out messy data with big spikes
 # filter(!(tree_id == "FSPM_77" & 
           #  timetk::between_time(date, start_date = "2022-01-02",
                                #  end_date = "2022-04-26"))) %>% 
  

  # in beech it makes nese not to include measurements after this point, 
  # because it was no leaf time :) 
 # filter(!(species == "FS" & timetk::between_time(timestamp, 
                                                #  start_date = "2021-11-04 00:00:00",
                                                #  end_date = "2021-12-31 00:00:00"))) 


# 3.2 tidying up the spiky mess!!!! ---------------------------------------
# correct for the spikes- check later
# so if the alpha values are insanely high or low, then we filter them out

sap_velocity <- sap_filter %>% 
  mutate(plot = as.character(plot)) %>%  # just to left join i converted the to character
  left_join(probe_correction %>% mutate(plot = as.character(plot))) %>% 
  ungroup() %>% 
  group_by(ID, year) %>% 
  fill(starts_with("dist"), .direction = c("downup")) %>% 
  left_join(sap_variables_cal %>% mutate(plot = as.character(plot))) %>%  # AND FIX THIS JOIN
  ungroup() %>% 
  group_by(ID, tree_id, year, timestamp) %>% 
  mutate(vc_hrm_outer = (((2*k_van)/(dist_down_outer + dist_upper_outer))*alpha_outer + 
                           ((dist_down_outer - dist_upper_outer)/(2*58.5))) * beta_wound_correction * 3600, 
         vc_hrm_inner = (((2*k_van)/(dist_down_inner + dist_upper_inner))*alpha_inner + 
                           ((dist_down_inner - dist_upper_inner)/(2*58.5))) * beta_wound_correction * 3600,  
         dma_inner = vc_hrm_inner,
         dma_outer = vc_hrm_outer) %>% 
  mutate(dma_outer_cor = if_else(dma_outer < 1.71, dma_outer, 9999),
         dma_outer_cor = if_else(dma_outer_cor > -0.1, dma_outer_cor, 9999),
         dma_inner_cor = if_else(dma_inner < 1.71, dma_inner, 9999),
         dma_inner_cor = if_else(dma_inner_cor > -0.1, dma_inner_cor, 9999)) %>% 
  mutate(na_class_inner = dma_inner_cor - lag(dma_inner_cor),
         na_class_outer = dma_outer_cor - lag(dma_outer_cor),
         dma_inner_cor = if_else(na_class_inner < -0.1 | 
                                   na_class_inner > 0.3, 9999, dma_inner_cor),
         dma_outer_cor = if_else(na_class_outer < -0.1 | 
                                   na_class_outer > 0.3, 9999, dma_outer_cor)) %>% 
  naniar::replace_with_na(replace = list(dma_outer_cor = 9999,
                                         dma_inner_cor = 9999)) %>% 
  relocate(year, .after = sensor) 


# 3.3 Interpolation of missing data --------------------------------------------
# we set up so many values as NA, now, let's do a simple interpolation.
# using the forecast package in R.


sap_velocity_clean <- sap_velocity %>% 
  group_by(tree_id, year, sensor, species, ID) %>% 
  arrange(tree_id, year, timestamp) %>% 
  filter(!dma_outer < -1) %>% 
  filter(!dma_inner < -1) %>% 
  filter(!c(dma_outer > 30 & species == "PM")) %>%
  filter(!c(dma_outer > 60 & species == "FS")) %>%
  filter(!c(dma_inner > 30 & species == "PM")) %>%
  filter(!c(dma_inner > 60 & species == "FS")) %>%
  mutate(timestamp = lubridate::ymd_hms(timestamp),
         dma_inner_imp = forecast::na.interp(dma_inner),
         dma_outer_imp = forecast::na.interp(dma_outer),
  )%>%
         # i have vomitted ts clean here
  select(-date) %>% 
  split(list(.$year, .$species)) %>% 
  map(~padr::pad(.)) %>% 
  bind_rows() 



sap_velocity_clean %>% 
  rowwise() %>% 
  mutate(fe = paste(ID, sensor, year), sep = "_") %>% 
  naniar::gg_miss_var(facet = fe)



