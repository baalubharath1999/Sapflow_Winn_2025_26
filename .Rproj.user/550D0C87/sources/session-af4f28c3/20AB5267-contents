#1. Preparation --------------------------------------------------------------
  # load required packages
  
  pacman::p_load(tidyverse, janitor)

# define parameters for calculating sapflux

wound_factor <- 0.25
thermal_cond <- 1
diam <- 30
bark_depth <- 1
sapwood_depth <- 1
dry_density_wood <- 0.7

# load data from all the sensors from all the plots

path <- "data/sap-flow/"
path_files <- list.files(path, pattern = ".dat", full.names = T)

data <- data_frame(files = path_files) %>% 
  mutate(contents = map(files, ~data.table::fread(.x, skip = 1))) 

data %>% 
  names()

unique(data$files)

# clean the data from the pure plot --------------------------------------

#CHECK <- data %>% 
 # filter(str_detect(files, "Stem_Data_PM")) %>% 
  #unnest()

data_pureplots_STEM <- data %>% 
  filter(str_detect(files, "Stem_Data")) %>% 
  unnest(cols = contents) %>% 
  mutate(
    species = str_sub(files, 30, 31),
    plot = species) %>% 
  identity()

unique(data_pureplots_STEM$plot)



data_pureplots_STEM_clean <- data_pureplots_STEM %>% 
  filter(!is.na(TIMESTAMP)) %>% 
  filter(!TIMESTAMP == "TS") %>% 
  pivot_longer(cols = -c(TIMESTAMP, plot, species, files,  RECORD),
               names_to = c("parameters", ".value"),
               names_pattern = "(.+)_(.+)") %>% 
  pivot_longer(cols = -c(TIMESTAMP, plot, files, species, RECORD, parameters),
               names_to = "sensor",
               values_to = "resu") %>% 
  distinct_all() %>% 
  # filter(!resu %in% c("L/hr", "cm/hr", "secs", "Smp")) %>% 
  group_by(TIMESTAMP, RECORD, sensor, files, plot, species) %>% 
  pivot_wider(
    names_from = parameters,
    values_from = resu) %>% 
  ungroup() %>% 
  mutate(TIMESTAMP = lubridate::ymd_hms(TIMESTAMP),
         date = lubridate::date(TIMESTAMP)) %>% 
  select(TIMESTAMP, RECORD, files, plot, species, date, sensor, everything()) %>% 
  filter(!is.na(date)) 


# some issues exist 
data_pureplots_STEM_clean_1 <- data_pureplots_STEM_clean %>% 
  mutate_at(vars(Pre_Temp_Down_Outer:Pulse_Duration), as.numeric) %>% 
  mutate(Pre_Temp_Down_Outer = gsub("NaN", "9999", Pre_Temp_Upper_Outer)) %>% 
  filter(!Pre_Temp_Down_Outer == 9999)


data_pureplots_STEM <- data_pureplots_STEM_clean_1 %>% 
  clean_names() %>% 
  remove_empty(which = "cols") %>% 
  filter(!is.na(date)) %>% 
  remove_empty(which = "cols") 

exists("data_pureplots_STEM_clean_1")


#here we need to combine both stem data and sapflow  
data_STEM <- data_pureplots_STEM %>%
  unite("ID", c(plot, sensor, species), sep= "_")%>%
  select(-files)%>%
  mutate(record= as.numeric(record))

names(data_STEM)

unique(data_STEM$ID)

sf_temp <- data_STEM %>%
  filter(ID %in% c("PM_b_PM")) %>%
  select(timestamp, ID, pre_temp_down_outer, pre_temp_down_inner, max_temp_down_outer,
         pulse_energy, heat_capacity_inner, heat_capacity_outer,
         post_temp_down_inner, post_temp_down_outer) %>%
  mutate(year=year(timestamp),
         species=str_sub(ID, -2),
         doy= yday(timestamp)) %>% 
  mutate(across(c(starts_with("pre"), starts_with("post"), starts_with("max"),
                  starts_with("heat")), ~as.numeric(.))) %>% 
  filter(!(pre_temp_down_outer < -10 | pre_temp_down_outer > 45)) 

sf_temp %>% 
  ggplot(aes(timestamp, post_temp_down_inner, group = ID, col = ID)) +
  geom_line() +
  geom_line(aes(y = post_temp_down_outer), linetype = 2, alpha = 0.5, col = "black") +
  labs(y = "Sapwood Temperature (0.5 cm)") +
  theme_bw()
names(sf_temp)

data_sapflow <- read_csv("outputs/data_sapflow.csv") 

str(data_sapflow$timestamp)
str(data_STEM$timestamp)

data_STEM <- data_STEM %>%
  mutate(timestamp = lubridate::ymd_hms(timestamp))  #forcing both timestamps to be posixct



data_sapflow_comb <- left_join(data_sapflow, data_STEM)

max(data_sapflow_comb$date)
min(data_sapflow_comb$date)

data_sapflow_comb %>% 
  select(!c(record,  contains("temp"))) %>% 
  write_csv("outputs/data_sapflow_comb.csv")

data_sapflow_comb %>% names()

# Now exporting multiple csv files at each sensor level-------------------------

data_sapflow_comb %>%
  mutate(timestamp = str_sub(timestamp, 1, 16)) %>% 
  select(ID, timestamp, alpha_outer:tmax_inner) %>% 
  filter(
    between(alpha_outer, -2, 3) | is.na(alpha_outer),
    between(alpha_inner, -2, 3) | is.na(alpha_inner),
    between(beta_outer, -2, 3) | is.na(beta_outer),
    between(beta_inner, -2, 3) | is.na(beta_inner)
  ) %>%
  #here just to check by ploting, not necessery------------
# mutate(timestamp = lubridate::ymd_hm(timestamp)) %>%
# This is the key step you were missing - reshape to long format
#select(ID, timestamp, alpha_outer, alpha_inner, beta_outer, beta_inner) %>%
#pivot_longer(cols = c(alpha_outer, alpha_inner, beta_outer, beta_inner),
#            names_to = "variable",
#           values_to = "value") %>%

#ggplot(aes(x = timestamp, y = value, color = variable)) +
#geom_line(alpha = 0.7) +
#facet_wrap(~ID, scales = "free_y") +
#labs(title = "All Alpha and Beta Values Over Time",
#    x = "Timestamp", 
#   y = "Values",
#  color = "Variable") +
#theme_bw() +
#theme(axis.text.x = element_text(angle = 45, hjust = 1))



nest(-ID) %>% 
  pwalk(~write_csv(x = .y, file = paste0(.x, ".csv") ))

# plotting rainy days in winnefeld 2025
climate_2025_winn<- read_csv("outputs/2025_climate_winnefeld.csv")



climate_2025_winn %>% 
  mutate(e_to_today = ifelse(is.na(e_to_today), 0, e_to_today),
         e_to_today_cum = cumsum(e_to_today),
         year = as.factor(year)) %>% 
  ggplot(aes(days_year, rain_tot, group = year)) +
  geom_col(fill = "gray") +theme_bw()


climate_2025_winn %>% 
  mutate(
    e_to_today = ifelse(is.na(e_to_today), 0, e_to_today),
    e_to_today_cum = cumsum(e_to_today),
    year = as.factor(year),
    date = lubridate::make_date(year = as.numeric(as.character(year)), month = 1, day = 1) + lubridate::days(days_year - 1)
  ) %>% 
  ggplot(aes(date, rain_tot, group = year)) +
  geom_col(fill = "black") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(x = "Month (2025)", y = "Daily precipitation (mm)") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
