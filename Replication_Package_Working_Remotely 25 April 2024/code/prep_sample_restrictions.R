#### Sample Restrictions for Our Main Sample ####
firm_data <- readRDS(file.path(data.path, "analysis_df_full_slim.RDS"))

firm_data <- firm_data %>%
  mutate(calls_per_working_hr = completed_calls_per_sch_hr)

full_df <- firm_data
# Limit to days where people take non-specialized calls
nrow(full_df)
n_distinct(full_df$id_employee)
full_df <- full_df %>%
  filter(calls_per_working_hr>0, call_type %in% c("L1", "L2", "L3")) 
nrow(full_df)
n_distinct(full_df$id_employee)

# Limit to those hired before the pandemic and after the retailer started hiring remote workers
nrow(full_df)
n_distinct(full_df$id_employee)
full_df <- full_df %>%
  filter(dt_hired >= as.Date("2018-07-01"), dt_hired < as.Date("2020-03-15"))
nrow(full_df)
n_distinct(full_df$id_employee)

# Exclude people who transitioned to remote work before the pandemic from the main analysis sample
nrow(full_df)
n_distinct(full_df$id_employee)
full_df <- full_df %>%
  filter(loc_remote==F | start_remote == "Start Remote")
nrow(full_df)
n_distinct(full_df$id_employee)

# Exclude <0.2% of days where employees are recorded as handling more than 15 calls per hour
quantile(full_df$calls_per_working_hr, c(0.95, 0.99, 0.999), na.rm=T)
nrow(full_df)
n_distinct(full_df$id_employee)
full_df <- full_df %>%
  filter(calls_per_working_hr<=15)
nrow(full_df)
n_distinct(full_df$id_employee)


full_df <- full_df %>%
  mutate(complete_call_avg_duration = active_call_minutes/drr2_count,
         complete_call_avg_duration = ifelse(complete_call_avg_duration>=quantile(complete_call_avg_duration, 0.99, na.rm = T), NA, complete_call_avg_duration))

# Limit to 6 months before and after the offices closed
nrow(full_df)
n_distinct(full_df$id_employee)
full_df <- full_df %>%
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30))
nrow(full_df)
n_distinct(full_df$id_employee)

# Exclude 2 people with missing age 
nrow(full_df)
n_distinct(full_df$id_employee)
table(full_df$age)
full_df <- full_df %>%
  filter(!is.na(age)) %>%
  group_by(id_employee) %>%
  mutate(age = as.numeric(round(mean(age + (dt - as.Date("2020-04-06"))/365, na.rm = T)))) %>%
  ungroup()
table(full_df$age)
nrow(full_df)
n_distinct(full_df$id_employee)

full_df %>% group_by(remote) %>% summarise(n_distinct(id_employee)) %>% ungroup()
mean(full_df$remote)
n_distinct(full_df$id_employee)
mean(full_df$female, na.rm = T)
mean(full_df$age, na.rm = T)
mean(full_df$days_in_co, na.rm = T)/30
mean(full_df$entry_pay_at_location, na.rm = T)
sum(full_df$potential_queue_work_time/60, na.rm = T)

full_df <- full_df %>%
  select(-starts_with("dt_2week")) %>%
  left_join(full_df %>%
              group_by(dt_week) %>%
              summarise(row=n()) %>%
              ungroup() %>%
              arrange(dt_week) %>%
              mutate(row = row_number()) %>%
              ungroup() %>%
              mutate(dt_2week = ifelse(floor(row/2)*2 ==row, as.character(dt_week), NA)) %>%
              fill(dt_2week, .direction = "up") %>%
              mutate(dt_2week = as.Date(dt_2week)) ,
            by = "dt_week") %>%
  select(-starts_with("dt_3week")) %>%
  left_join(full_df %>%
              group_by(dt_week) %>%
              summarise(row=n()) %>%
              ungroup() %>%
              arrange(dt_week) %>%
              mutate(row = row_number()) %>%
              ungroup() %>%
              mutate(dt_3week = ifelse(floor(row/3)*3 ==row, as.character(dt_week), NA)) %>%
              fill(dt_3week, .direction = "up") %>%
              mutate(dt_3week = as.Date(dt_3week)) ,
            by = "dt_week") %>%
  mutate(dt_3week = ifelse(is.na(dt_3week), as.character(dt_2week), as.character(dt_3week)),
         dt_3week = as.Date(dt_3week, format = "%Y-%m-%d")) 


full_df <- full_df %>% 
  group_by(time_zone, dt, call_type, gender, age) %>%
  mutate(n_remote = sum(loc_remote),
         n_onsite = sum(loc_remote==F)) %>%
  ungroup() %>%
  mutate(weight = ifelse(loc_remote, (n_remote + n_onsite)/n_remote, (n_remote + n_onsite)/n_onsite)) 


full_df <- full_df %>% 
  group_by(id_employee) %>% 
  mutate(last_day = max(ifelse(post_covid == 0, dt, NA), na.rm=T),
         tenure_at_covid = ifelse(dt == last_day, days_in_co, NA),
         max_tenure_at_covid = max(tenure_at_covid, na.rm=T)) %>% 
  ungroup() %>% 
  mutate(tenure_at_covid = ifelse(is.na(tenure_at_covid) , as.Date("2020-03-15") - dt_hired, tenure_at_covid)) %>% 
  mutate(max_tenure_at_covid = ifelse(is.na(max_tenure_at_covid) | max_tenure_at_covid == -Inf, as.Date("2020-03-15") - dt_hired, max_tenure_at_covid)) %>% 
  mutate(b_tenure_low = ifelse(max_tenure_at_covid<182, 1, 0),
         tenure_low =  ifelse(b_tenure_low==1, T, F))

table(is.na(full_df$max_tenure_at_covid))
table(full_df$tenure_low)
table(full_df$b_tenure_low)


full_df <- full_df %>% 
  mutate(tenure_q = case_when(max_tenure_at_covid <= quantile(max_tenure_at_covid, 0.2,na.rm = T) ~ "Q1",
                              max_tenure_at_covid <= quantile(max_tenure_at_covid, 0.4,na.rm = T) ~ "Q2",
                              max_tenure_at_covid <= quantile(max_tenure_at_covid, 0.6,na.rm = T) ~ "Q3",
                              max_tenure_at_covid <= quantile(max_tenure_at_covid, 0.8,na.rm = T) ~ "Q4",
                              max_tenure_at_covid <= quantile(max_tenure_at_covid, 1,na.rm = T) ~ "Q5"))

summary(full_df$max_tenure_at_covid)
table(full_df$tenure_q)


full_df <- full_df %>%
  mutate(mo_tenure_at_covid = max_tenure_at_covid/30,
         mo_tenure_at_covid = ifelse(max_tenure_at_covid==-Inf, NA, mo_tenure_at_covid),
         tenure_at_covid_z =(mo_tenure_at_covid - mean(mo_tenure_at_covid, na.rm  = T))/sd(mo_tenure_at_covid, na.rm = T))


saveRDS(full_df, file.path(derived.data.path, "analysis_df_slim.RDS"))
