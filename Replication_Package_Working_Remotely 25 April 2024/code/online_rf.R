
#### -------------------- Read in Data ----------------------------- ######
# This is our main analysis sample for the diff-in-diff in productivity around the office closures.
# This limits to call-center workers answering calls on each day. 
full_df <- readRDS(file.path(derived.data.path, "analysis_df_slim.Rds"))

# For attendance as well as promotions and other career outcomes, we need the sample to include
# people who do not answer calls on any given day. 
headcount <- readRDS(file.path(data.path, "analysis_df_full_slim.RDS")) %>%
  filter(dt_hired < as.Date("2020-03-15"))


#### .------------------------------------------------------------------- ######
#### ----------------------- Figure A.1: Attendance ----------------------------------------- ######
headcount_samp <- headcount %>%
  filter(id_employee %in% unique(full_df$id_employee)) %>%
  mutate(call_type = ifelse(!is.na(call_type), call_type, case_when(csr_level=="Associate" ~ "L1", csr_level=="Standard" ~ "L2", csr_level == "Senior" ~ "L3"))) %>%
  filter(call_type %in% c("L1", "L2", "L3") | 
           csr_level %in% c("Standard", "Senior", "Associate")) %>%
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30)) %>%
  left_join(full_df %>% group_by(dt_week, dt_3week) %>%
              summarise(count=n()) %>% ungroup() %>% select(-count),
            by = "dt_week") %>%
  mutate(sch_minutes = working_minutes + ifelse(absent_minutes >= 8*60, 8*60, absent_minutes))  %>%
  mutate(sch_minutes = ifelse(is.na(sch_minutes),
                              sch_tot_scheduled_min,
                              sch_minutes))


headcount_samp %>%
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  mutate(absent_minutes = ifelse(absent_minutes>=8*60, 8*60, absent_minutes)) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(absent = mean(absent_minutes, na.rm = T)) %>%
  ungroup() %>%
  pivot_longer(c( "absent"), 
               names_to = "time_type", values_to="min") %>%
  mutate(time_type = factor(time_type, levels = c( "absent", "absent_day"),
                            labels = c("Absent Minutes\n", "% Absent for Full Day\n") )) %>%
  ggplot(aes(x = dt_3week, y = min, color = `Initial Job`,
             linetype = `Initial Job`,
             shape = `Initial Job`)) + geom_point() + geom_line() + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Absent Min.") + ann_x_date + 
  geom_hline(yintercept = 0)
ggsave(file.path(output.path, "covid_did_absent_min.pdf"), width = 8, height = 4.5, dpi = 300)

headcount_samp %>%
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(sch_minutes = mean(sch_minutes/60, na.rm = T)) %>%
  ungroup() %>% 
  pivot_longer(c( "sch_minutes"), 
               names_to = "time_type", values_to="min") %>%
  mutate(time_type = factor(time_type, levels = c("sch_minutes", "working_minutes"),
                            labels = c("Scheduled Hours\n", "Working Hours\n"))) %>%
  ggplot(aes(x = dt_3week, y = min, color = `Initial Job`,
             shape = `Initial Job`)) + geom_point() + geom_line() + 
  geom_hline(yintercept = 8, color = "grey50", linetype = "dashed") +
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + ylim(0,9) + scale_y_continuous(breaks = c(0,1,2,3,4,5,6,7,8,9, 10),
                                              limits = c(6,9)) + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Scheduled Hours") + ann_x_date 
ggsave(file.path(output.path, "covid_did_scheduled_time.pdf"), width = 8, height = 4.5, dpi = 300)

#### .------------------------------------------------------------------- ######
#### ----------------------- Figure A.2: Time Use ----------------------------------------- ######
full_df %>%
  group_by(dt_3week, start_remote) %>%
  summarise(`Call` = mean(sch_call_work_min/60, na.rm = T),
            `Email` = mean((sch_messenger_min+ sch_email_min)/60, na.rm = T),
            `Other` = mean(sch_tot_worked_min/60-sch_call_work_min/60-(sch_email_min+sch_messenger_min)/60, na.rm = T)) %>%
  ungroup() %>%
  pivot_longer(c("Call", "Email", "Other"), names_to="time_type",
               values_to = "time") %>%
  filter(!is.na(time)) %>%
  mutate(`Initial Job` = factor(start_remote, levels = c("Start On-Site", "Start Remote"),
                                labels = c("On-Site", "Remote"))) %>%
  ggplot(aes(x = dt_3week, y = time, color = `Initial Job`,
             shape = `Initial Job`, linetype = `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point() + geom_line() + 
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2020-04-01")))  +
  labs(x = "Week", y = "Avg. Hours Per Day") + 
  geom_hline(yintercept = 0, color = "grey") + 
  facet_grid(. ~time_type) + 
  ann_x_date + ann_y_date + 
  theme(strip.text = element_text(face="plain"))
ggsave(file.path(output.path, "covid_did_schedule.pdf"), width = 8, height = 4, dpi = 300)

#### .------------------------------------------------------------------- ######
#### ----------------------- Figure A.3: Differential Call Trajectory ----------------------------------------- ######

full_df %>% filter(dt < as.Date("2020-03-15"))  %>%
  mutate(tenure = floor(tenure/30)) %>%
  group_by(tenure) %>%
  summarise(`Calls/Hour` = weighted.mean(completed_calls_per_sch_hr, w = weight, na.rm = T)) %>%
  ungroup()
weighted.mean(full_df %>% filter(dt < as.Date("2020-03-15")) %>%
       pull(completed_calls_per_sch_hr), w = full_df %>% filter(dt < as.Date("2020-03-15")) %>%
         pull(weight), na.rm=T)
1 - 2.98/3.726

pre_covid <- full_df %>% filter(dt < as.Date("2020-03-15")) %>%
  mutate(months_in_co = days_in_co/30,
         remote_months_in_co = ifelse(loc_remote, months_in_co, NA),
         q_months_in_co = case_when(months_in_co <= quantile(months_in_co, 0.1, na.rm = T) ~ "Q1",
                                    months_in_co <= quantile(months_in_co, 0.2, na.rm = T) ~ "Q2",
                                    months_in_co <= quantile(months_in_co, 0.3, na.rm = T) ~ "Q3",
                                    months_in_co <= quantile(months_in_co, 0.4, na.rm = T) ~ "Q4",
                                    months_in_co <= quantile(months_in_co, 0.5, na.rm = T) ~ "Q5",
                                    months_in_co <= quantile(months_in_co, 0.6, na.rm = T) ~ "Q6",
                                    months_in_co <= quantile(months_in_co, 0.7, na.rm = T) ~ "Q7",
                                    months_in_co <= quantile(months_in_co, 0.8, na.rm = T) ~ "Q8",
                                    months_in_co <= quantile(months_in_co, 0.9, na.rm = T) ~ "Q9",
                                    months_in_co <= quantile(months_in_co, 1, na.rm = T) ~ "Q10"),
         q5_months_in_co = case_when(months_in_co <= quantile(months_in_co, 0.2, na.rm = T) ~ "Q1",
                                     months_in_co <= quantile(months_in_co, 0.4, na.rm = T) ~ "Q2",
                                     months_in_co <= quantile(months_in_co, 0.6, na.rm = T) ~ "Q3",
                                     months_in_co <= quantile(months_in_co, 0.8, na.rm = T) ~ "Q4",
                                     months_in_co <= quantile(months_in_co, 1, na.rm = T) ~ "Q5"))

pre_covid %>%
  filter(dt < as.Date("2020-03-15")) %>%
  mutate(tenure_group = floor(tenure/30)) %>%
  mutate(`Initial Job` = factor(start_remote, levels = c("Start On-Site", "Start Remote"),
                                labels = c("On-Site", "Remote"))) %>%
  group_by(tenure_group, `Initial Job`) %>%
  summarise(tenure =  weighted.mean(tenure, w = weight, na.rm=T),
            `Calls/Hour` = weighted.mean(completed_calls_per_sch_hr, w = weight, na.rm = T)) %>%
  ungroup() %>%
  ggplot(aes(x = tenure, y = `Calls/Hour`, color = `Initial Job`, shape = `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point() + geom_line() + 
  g15c_style + 
  labs(x = "Months at the Firm", y = "Calls Per Hour") + 
  geom_hline(yintercept = 0, color = "grey") + 
  theme(strip.text = element_text(face="plain"))
ggsave(file.path(output.path, sprintf("trajectory_calls_per_hour_by_remote.pdf")), width = 8, height = 4.5, dpi = 300)

pre <- felm(completed_calls_per_sch_hr ~ q5_months_in_co:remote | q5_months_in_co + paste(round(age),      female) + paste(dt,time_zone,call_type) | 0 | id_employee, 
            pre_covid %>% filter(dt < as.Date("2020-03-15")))
summary(pre)
summarise_fit(pre, "gap") %>%
  mutate(q5_months_in_co = str_remove(str_extract(input, "months_in_coQ[0-9][0-9]?"), "months_in_co")) %>%
  left_join(pre_covid %>% filter(dt < as.Date("2020-03-15")) %>%
              group_by(q5_months_in_co) %>% 
              summarise(tenure = mean(days_in_co/30, na.rm = T)) %>%
              ungroup(), by = c("q5_months_in_co")) %>% 
  ggplot(aes(x = tenure, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_hline(yintercept = 0) + 
  geom_point(size =2) + geom_errorbar(size = 0.75) + 
  labs(x = "Months at the Firm", y = "Pre-Covid Difference in Calls Per Hour\nRemote vs. On-Site") + 
  g15c_style
ggsave(file.path(output.path, "pre_covid_gap_calls.pdf"), width = 8, height = 4.5, dpi = 300)




#### .------------------------------------------------------------------- ######
####-------------  Figure A.4: Bandwidth Robustness -----------####
bw_fits <- NULL
for(bw in c(1:18)) {
  f4 <- felm(completed_calls_per_sch_hr ~ post : onsite |   id_employee +      paste(post, female, age) + paste(dt, time_zone, call_type) | 0 | id_employee, 
             data =headcount %>% 
               mutate(post = ifelse(dt <= as.Date("2020-04-06"), 0, 1)) %>% 
               filter(completed_calls_per_sch_hr>0, 
                      completed_calls_per_sch_hr<=15,
                      dt >=as.Date("2020-04-06") | dt<as.Date("2020-03-15"),
                      dt <= as.Date("2020-04-06") + months(bw) &
                        dt > as.Date("2020-03-15") - months(bw)))
  
  bw_fits <- bind_rows(bw_fits, summarise_fit(f4, "preferred") %>%
                         mutate(bw = bw))
}
bw_fits %>% 
  filter(input == "post:onsite") %>%
  mutate(bw_type = ifelse(bw==6, "Actual", "Alternative"),
         fit_type = factor(fit_type, levels = c("preferred", "all"),
                           labels = c("Preferred Controls", "All Controls"))) %>%
  ggplot(aes(x = bw, y = coef, ymin = coef-1.96*se,
             ymax = coef+1.96*se, color = bw_type, 
             shape = bw_type)) + geom_point(position = position_dodge(width = 0.5)) + 
  geom_errorbar(width = 0.3, position = position_dodge(width = 0.5)) + g15c_style + 
  geom_hline(yintercept = 0) + 
  scale_color_manual(values = g15c_colors[c(1,3)]) + 
  guides(color = "none", shape= "none") + 
  labs(x = "Months in Bandwidth", 
       y = "Diff-in-Diff Estimate on Calls per Hour")
ggsave(file.path(output.path,"bw_robustness.pdf"), width = 8, height = 4.5, dpi = 300)


#### .------------------------------------------------------------------- ######
####-------------  Figure A.5: Permute Date of Treatment -----------####
mos <- unique(headcount %>% filter(dt_month >= as.Date("2019-11-01"),
                                   dt_month <= as.Date("2020-11-01")) %>% pull(dt_month))
regs <- NULL
for(i in mos){
  print(as.Date(i))
  f4 <- felm(completed_calls_per_sch_hr ~ post : onsite |   id_employee +      paste(post, female, age) + paste(dt, time_zone, call_type) | 0 | id_employee, 
             data =headcount %>% 
               mutate(post = ifelse(dt <= as.Date(i), 0, 1)) %>% 
               filter(completed_calls_per_sch_hr>0, 
                      completed_calls_per_sch_hr<=15,
                      dt <= as.Date(i) + months(2) &
                        dt > as.Date(i) - months(2)))
  regs <- regs %>% 
    bind_rows(summarise_fit(f4, as.Date(i)))
}

regs %>% 
  filter(input == "post:onsite")  %>% 
  filter(fit_type <= as.Date("2020-11-01")) %>%
  mutate(placebo = ifelse(fit_type %in% c(as.Date("2020-03-01"), as.Date("2020-04-01")),
                          "Treated", "Placebo")) %>% 
  ggplot(aes(x = fit_type, y = coef, ymin = coef  - 1.96 * se, ymax = coef + 1.96*se,
             color = placebo, shape = placebo)) +
  geom_hline(yintercept = 0, color = "grey") +
  geom_point(size = 2.5) + geom_errorbar() +
  g15c_style + 
  theme(legend.title = element_blank()) + 
  scale_color_manual(values = c(g15c_colors[3], g15c_colors[6]))+
  guides(errorbar = "none", line = "none")+
  scale_x_date(date_breaks = "4 month", date_labels = "%b %Y") +
  labs(x = "", y = "Diff-in-Diff Coefficient")
ggsave(file.path(output.path,"placebo_permuting_date_of_closure_2mo_bw.pdf"), width = 8, height = 4.5, dpi = 300)

#### .------------------------------------------------------------------- ######
####-------------  Figure A.6: Limit to $14/hour Locations -----------####
full_df_14 <- full_df %>%
  filter(entry_pay_at_location==14)

full_df_14 <- full_df_14 %>% 
  group_by(time_zone, dt, call_type, gender, age) %>%
  mutate(n_remote = sum(loc_remote),
         n_onsite = sum(loc_remote==F)) %>%
  ungroup() %>%
  mutate(weight = ifelse(loc_remote, (n_remote + n_onsite)/n_remote, (n_remote + n_onsite)/n_onsite)) 
full_df_14 %>%
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            calls_per_working_hr = weighted.mean(calls_per_working_hr, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(calls_per_working_hr)) %>%
  ggplot(aes(x = dt_3week, 
             y = calls_per_working_hr, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_y_continuous(breaks = c(0:4), labels = paste0("  ", c(0:4))) +
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Calls per Hour") + ann_x_date + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.85, 0.25)) +
  geom_hline(yintercept = 0, color = "grey50") 
ggsave(file.path(output.path, "covid_did_full_did_14hr_reweight.pdf"), width = 8, height = 4, dpi = 300)


#### .------------------------------------------------------------------- ######
####-------------  Figure A.7: Decomposition of Productivity Effect -----------####
f1 <- felm(pct_on_phone ~ post_covid : onsite + onsite | id_employee + paste(post_covid, female, age) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            pct_on_phone = weighted.mean(pct_on_phone, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(pct_on_phone)) %>%
  ggplot(aes(x = dt_3week, 
             y = pct_on_phone, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "% On Phone when Scheduled") + ann_x_date + 
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-07-10"), y = 95, size = 5) + ylim(60, 100)
ggsave(file.path(output.path, "covid_did_pct_on_phone_did_reweighted.pdf"), width = 8, height = 4, dpi = 300)


f1 <- felm(complete_call_avg_duration ~ post_covid : onsite + onsite | id_employee +  paste(post_covid, age, female) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            complete_call_avg_duration = weighted.mean(complete_call_avg_duration, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(complete_call_avg_duration)) %>%
  ggplot(aes(x = dt_3week, 
             y = complete_call_avg_duration, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-07-10"), y = 16, size = 5) + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Minutes per Call") + ylim(9,18)
ggsave(file.path(output.path, "covid_did_min_per_completed_call_reweighted.pdf"), width = 8, height = 4.5, dpi = 300)



#### .------------------------------------------------------------------- ######
####-------------  Figure A.8: Hold Time -----------####
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            not_ready_per_call = weighted.mean(not_ready_minutes/calls_handled, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(not_ready_per_call)) %>%
  ggplot(aes(x = dt_3week, 
             y = not_ready_per_call, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=4) + geom_line(size = 1) +
  g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Hold Minutes per Call") + ann_x_date + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.25, 0.25))  + 
   geom_hline(yintercept = 0, color = "grey")
ggsave(file.path(output.path, "covid_did_not_ready_did_slide_reweight.pdf"), width = 8, height = 5.5, dpi = 300)

f1 <- felm(not_ready_per_call ~ post_covid : onsite + onsite | id_employee + paste(post_covid, female, round(age)) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
fink <- felm(not_ready_per_call ~ onsite + dt_3week  +  dt_3week:onsite  |  id_employee + paste(post_covid, female, round(age)) + paste(dt, call_type, time_zone) | 0 | id_employee, 
             data =full_df  %>% mutate( dt_3week=factor(dt_3week, levels = as.character(unique(c(as.Date("2020-03-01", "%Y-%m-%d"),unique(full_df$dt_3week)))))))
points <- summarise_fit(fink, "fink") %>%
  filter(str_detect(input, "onsite"), str_detect(input, "dt_.?week")) %>%
  mutate(dt_2week = as.Date(str_extract(input, "20(18|19|20)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
bind_rows(tibble(dt_2week=as.Date("2020-03-01"),
                 se = 0, coef = 0), points) %>% 
  ggplot(aes(x  = dt_2week, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_hline(yintercept = 0,  color = "grey") + 
  geom_point(color=g15c_colors[4], size = 4) + geom_ribbon(fill=g15c_colors[4],alpha = 0.3) + 
  geom_line(color=g15c_colors[4], size = 1) + 
  labs(x = "Week") + g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-06-10"), y = 0.5, size = 10) + 
  labs(y = "Gap in Hold Min.") 
ggsave(file.path(output.path, "event_finkel_basic_full_df_not_ready.pdf"), width = 8, height = 5.5, dpi = 300)

not_ready_tenure_q <- felm(not_ready_per_call ~ post_covid : onsite : tenure_q | id_employee +  paste(post_covid, tenure_q) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summarise_fit(not_ready_tenure_q, 
              "drr2") %>%
  mutate(tenure_q = str_extract(input, "Q[0-9]")) %>%
  left_join(full_df %>% group_by(tenure_q) %>% summarise(tenure = mean(days_in_co)) %>% ungroup(), by = "tenure_q") %>%
  ggplot(aes(x = tenure, y = coef, ymin=coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, color = "grey") + 
  geom_point(color = g15c_colors[2], size = 2) + geom_errorbar(color = g15c_colors[2], size = 0.75) + g15c_style + 
  labs(x = "Days in Firm Before Covid-19",
       y = "Diff-in-Diff Est.")
ggsave(file.path(output.path, "covid_did_hold_min_by_tenure.pdf"), width = 8, height = 3, dpi = 300)


#### .------------------------------------------------------------------- ######
####-------------  Figure A.9: Hold Time > 2 Min. -----------####
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            not_ready_per_call = 100*weighted.mean(not_ready_minutes/calls_handled>2, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(not_ready_per_call)) %>%
  ggplot(aes(x = dt_3week, 
             y = not_ready_per_call, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=4) + geom_line(size = 1) +
  g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "% Hold Time > 2 Min.") + ann_x_date + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.25, 0.25))  + 
  geom_hline(yintercept = 0, color = "grey")
ggsave(file.path(output.path, "covid_did_not_ready_over_2min_did_slide_reweight.pdf"), width = 8, height = 5.5, dpi = 300)

f1 <- felm(not_ready_per_call ~ post_covid : onsite + onsite | id_employee + paste(post_covid, female, round(age)) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>% mutate(not_ready_per_call = 100*(not_ready_per_call>2)))
fink <- felm(not_ready_per_call ~ onsite + dt_3week  +  dt_3week:onsite  |  id_employee + paste(post_covid, female, round(age)) + paste(dt, call_type, time_zone) | 0 | id_employee, 
             data =full_df  %>% mutate( dt_3week=factor(dt_3week, levels = as.character(unique(c(as.Date("2020-03-01", "%Y-%m-%d"),unique(full_df$dt_3week))))))%>% mutate(not_ready_per_call = 100*(not_ready_per_call>2)))
points <- summarise_fit(fink, "fink") %>%
  filter(str_detect(input, "onsite"), str_detect(input, "dt_.?week")) %>%
  mutate(dt_2week = as.Date(str_extract(input, "20(18|19|20)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
bind_rows(tibble(dt_2week=as.Date("2020-03-01"),
                 se = 0, coef = 0), points) %>% 
  ggplot(aes(x  = dt_2week, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_hline(yintercept = 0,  color = "grey") + 
  geom_point(color=g15c_colors[4], size = 4) + geom_ribbon(fill=g15c_colors[4],alpha = 0.3) + 
  geom_line(color=g15c_colors[4], size = 1) + 
  labs(x = "Week") + g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-06-10"), y = -5, size = 10) + 
  labs(y = "Gap in Hold Time > 2 Min.") 
ggsave(file.path(output.path, "event_finkel_basic_full_df_not_ready_2min.pdf"), width = 8, height = 5.5, dpi = 300)

not_ready_tenure_q <- felm(not_ready_per_call ~ post_covid : onsite : tenure_q | id_employee +  paste(post_covid, tenure_q) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%
                             mutate(not_ready_per_call = 100*(not_ready_per_call>2)))
summarise_fit(not_ready_tenure_q, 
              "drr2") %>%
  mutate(tenure_q = str_extract(input, "Q[0-9]")) %>%
  left_join(full_df %>% group_by(tenure_q) %>% summarise(tenure = mean(days_in_co)) %>% ungroup(), by = "tenure_q") %>%
  ggplot(aes(x = tenure, y = coef, ymin=coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, color = "grey") + 
  geom_point(color = g15c_colors[2], size = 2) + geom_errorbar(color = g15c_colors[2], size = 0.75) + g15c_style + 
  labs(x = "Days in Firm Before Covid-19",
       y = "Diff-in-Diff Est.")
ggsave(file.path(output.path, "covid_did_hold_min_over_2min_by_tenure.pdf"), width = 8, height = 3, dpi = 300)

#### .------------------------------------------------------------------- ######
####-------------  Figure A.10: Pre-Covid Differences in Hold Times -----------####
pre_covid <- full_df %>% filter(dt < as.Date("2020-03-15")) %>%
  mutate(months_in_co = days_in_co/30,
         remote_months_in_co = ifelse(loc_remote, months_in_co, NA),
         q_months_in_co = case_when(months_in_co <= quantile(months_in_co, 0.125, na.rm = T) ~ "Q1",
                                    months_in_co <= quantile(months_in_co, 0.25, na.rm = T) ~ "Q2",
                                    months_in_co <= quantile(months_in_co, 0.375, na.rm = T) ~ "Q3",
                                    months_in_co <= quantile(months_in_co, 0.5, na.rm = T) ~ "Q4",
                                    months_in_co <= quantile(months_in_co, 0.625, na.rm = T) ~ "Q5",
                                    months_in_co <= quantile(months_in_co, 0.75, na.rm = T) ~ "Q6",
                                    months_in_co <= quantile(months_in_co, 0.875, na.rm = T) ~ "Q7",
                                    months_in_co <= quantile(months_in_co, 1, na.rm = T) ~ "Q8"),
         q5_months_in_co = case_when(months_in_co <= quantile(months_in_co, 0.2, na.rm = T) ~ "Q1",
                                     months_in_co <= quantile(months_in_co, 0.4, na.rm = T) ~ "Q2",
                                     months_in_co <= quantile(months_in_co, 0.6, na.rm = T) ~ "Q3",
                                     months_in_co <= quantile(months_in_co, 0.8, na.rm = T) ~ "Q4",
                                     months_in_co <= quantile(months_in_co, 1, na.rm = T) ~ "Q5"))

not_ready_pre <- felm(not_ready_per_call ~ q5_months_in_co:remote | q5_months_in_co +  paste(dt,time_zone,call_type) | 0 | id_employee, 
                      pre_covid %>% filter(dt < as.Date("2020-03-15")) %>%
                        mutate(callback = 100*(1-drr2_avg)))
pre_covid %>%
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(q5_months_in_co, `Initial Job`) %>%
  summarise(not_ready_per_call = mean(not_ready_per_call, na.rm = T),
            tenure=mean(days_in_co, na.rm = T)) %>%
  ungroup() %>%
  ggplot(aes(x = tenure, y =not_ready_per_call)) + 
  geom_point(aes(color = `Initial Job`, shape = `Initial Job`, linetype = `Initial Job`), size = 2) + 
  geom_line(aes(color = `Initial Job`, shape = `Initial Job`, linetype = `Initial Job`), size = 0.75) + 
  g15c_style + labs(x = "Days in Firm", y = "Hold Min. Per Call") +
  geom_hline(yintercept = 0) + 
  theme(legend.position = "right") + 
  geom_text(data = summarise_fit_2d(not_ready_pre, "gap") %>%
              mutate(q5_months_in_co = str_remove(str_extract(input, "months_in_coQ[0-9][0-9]?"), "months_in_co")) %>%
              left_join(pre_covid %>% filter(dt < as.Date("2020-03-15")) %>%
                          group_by(q5_months_in_co) %>% 
                          summarise(tenure = mean(days_in_co, na.rm = T)) %>%
                          ungroup(), by = c("q5_months_in_co")) %>%
              filter(stars != ""),
            aes( y = 0.5,
                 x = ifelse(q5_months_in_co == "Q1", 50,
                            425), 
                 label = paste(res_line1, res_line2, sep = "\n")),
            size = 5) + xlim(0, 450)
ggsave(file.path(output.path, "pre_covid_hold_time_patterns.pdf"), width = 8, height = 6, dpi = 300)


#### .------------------------------------------------------------------- ######
####-------------  Figure A.11: Call-Back Rates -----------####
summary(full_df$pct_2day_call_back)
f1 <- felm(pct_2day_call_back ~ post_covid : onsite + onsite | id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            pct_2day_call_back = weighted.mean(pct_2day_call_back, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(pct_2day_call_back)) %>%
  ggplot(aes(x = dt_3week, 
             y = pct_2day_call_back, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=4) + geom_line(size = 1) +
  g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "% Call Back in Two Days") + ann_x_date + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.25, 0.25)) 
ggsave(file.path(output.path, "covid_did_call_back_did_slide_reweight.pdf"), width = 8, height = 5.5, dpi = 300)

f1 <- felm(pct_2day_call_back ~ post_covid : onsite + onsite | id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
fink <- felm(pct_2day_call_back ~ onsite + dt_3week  +  dt_3week:onsite  |  id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, 
             data =full_df  %>% mutate( dt_3week=factor(dt_3week, levels = as.character(unique(c(as.Date("2020-03-01", "%Y-%m-%d"),unique(full_df$dt_3week)))))))
points <- summarise_fit(fink, "fink") %>%
  filter(str_detect(input, "onsite"), str_detect(input, "dt_.?week")) %>%
  mutate(dt_2week = as.Date(str_extract(input, "20(18|19|20)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
bind_rows(tibble(dt_2week=as.Date("2020-03-01"),
                 se = 0, coef = 0), points) %>% 
  ggplot(aes(x  = dt_2week, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_hline(yintercept = 0,  color = "grey") + 
  geom_point(color=g15c_colors[4], size=4) + geom_ribbon(fill=g15c_colors[4],alpha = 0.3) + 
  geom_line(color=g15c_colors[4], size = 1) + 
  labs(x = "Week") + g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-06-10"), y = 1.5, size = 10) + 
  labs(y = "Gap in % Call Back") 
ggsave(file.path(output.path, "event_finkel_basic_full_df_call_back.pdf"), width = 8, height = 5.5, dpi = 300)

drr2_tenure_q <- felm(pct_2day_call_back ~ post_covid : onsite : tenure_q | id_employee +  paste(post_covid, tenure_q) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                        filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summarise_fit(drr2_tenure_q, 
              "drr2") %>%
  mutate(tenure_q = str_extract(input, "Q[0-9]")) %>%
  left_join(full_df %>% group_by(tenure_q) %>% summarise(tenure = mean(days_in_co)) %>% ungroup(), by = "tenure_q") %>%
  ggplot(aes(x = tenure, y = coef, ymin=coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, color = "grey") + 
  geom_point(size = 2, color = g15c_colors[2]) + 
  geom_errorbar(size=0.75,color = g15c_colors[2]) + g15c_style + 
  labs(x = "Days in Firm Before Covid-19",
       y = "Diff-in-Diff Est.")
ggsave(file.path(output.path, "covid_did_drr2_avg_by_tenure.pdf"), width = 8, height = 3, dpi = 300)

#### .------------------------------------------------------------------- ######
####-------------  Figure A.12: Customer Satisfaction -----------####
f1 <- felm(csat_avg ~ post_covid : onsite + onsite | id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(f1)
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_3week, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            csat_avg = weighted.mean(csat_avg, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_3week), !is.na(csat_avg)) %>%
  ggplot(aes(x = dt_3week, 
             y = csat_avg, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=4) + geom_line(size = 1) +
  g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Satisfaction Rating") + ann_x_date + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.2, 0.25)) + 
  ylim(4.25,5)
ggsave(file.path(output.path, "covid_did_csat_did_slide_reweight.pdf"), width = 8, height = 5.5, dpi = 300)


f1 <- felm(csat_avg ~ post_covid : onsite + onsite | id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
fink <- felm(csat_avg ~ onsite + dt_3week  +  dt_3week:onsite  |  id_employee + paste(age, female, post_covid) + paste(dt, call_type, time_zone) | 0 | id_employee, 
             data =full_df  %>% mutate( dt_3week=factor(dt_3week, levels = as.character(unique(c(as.Date("2020-03-01", "%Y-%m-%d"),unique(full_df$dt_3week)))))))
points <- summarise_fit(fink, "fink") %>%
  filter(str_detect(input, "onsite"), str_detect(input, "dt_.?week")) %>%
  mutate(dt_2week = as.Date(str_extract(input, "20(18|19|20)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
bind_rows(tibble(dt_2week=as.Date("2020-03-01"),
                 se = 0, coef = 0), points) %>% 
  ggplot(aes(x  = dt_2week, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_hline(yintercept = 0,  color = "grey") + 
  geom_point(color=g15c_colors[4], size = 4) + geom_ribbon(fill=g15c_colors[4],alpha = 0.3) + 
  geom_line(color=g15c_colors[4],size=1) + 
  labs(x = "Week") + g15c_style_big + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-06-10"), y = 0.075, size = 10) + 
  labs(y = "Gap in Satisfaction") 
ggsave(file.path(output.path, "event_finkel_basic_full_df_csat_avg.pdf"), width = 8, height = 5.5, dpi = 300)

csat_avg_tenure_q <- felm(csat_avg ~ post_covid : onsite : tenure_q  | id_employee +  paste(post_covid, tenure_q) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summarise_fit(csat_avg_tenure_q, 
              "drr2") %>%
  mutate(tenure_q = str_extract(input, "Q[0-9]")) %>%
  left_join(full_df %>% group_by(tenure_q) %>% summarise(tenure = mean(days_in_co)) %>% ungroup(), by = "tenure_q") %>%
  ggplot(aes(x = tenure, y = coef, ymin=coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, color = "grey") + 
  geom_point(color = g15c_colors[2], size = 2) + geom_errorbar(color = g15c_colors[2], size = 0.75) + g15c_style + 
  labs(x = "Days in Firm Before Covid-19",
       y = "Diff-in-Diff Est.")
ggsave(file.path(output.path, "covid_did_csat_by_tenure.pdf"), width = 8, height = 3, dpi = 300)


#### .------------------------------------------------------------------- ######
####-------------  Figure A.13: Pre-Covid Event Study -----------####
es_df <- headcount %>% 
  filter(start_remote != "Start Remote",  completed_calls_per_sch_hr>0, completed_calls_per_sch_hr<15,dt>=as.Date("2019-01-01"),  post_covid==0, is.na(dt_switch_to_remote) | (abs(dt-dt_switch_to_remote) <= 6*30)) %>%
  mutate(call_type = ifelse(!is.na(call_type), call_type, case_when(csr_level=="Associate" ~ "L1", csr_level=="Standard" ~ "L2", csr_level == "Senior" ~ "L3"))) %>%
  filter(call_type %in% c("L1", "L2", "L3")) %>%
  mutate(switcher = !is.na(dt_switch_to_remote))

es_df %>% filter(switcher) %>%  summarise(n_distinct(id_employee))

# Create a stacked event study as in Dube et al. (2023)
es_full <- bind_rows(es_df %>% 
                       filter(switcher==T) %>%
                       mutate(event_dt_switch_to_remote = dt_switch_to_remote,
                              switcher_id_employee = id_employee,
                              weight = 1),
                     es_df %>%
                       filter(switcher == F) %>%
                       left_join(es_df %>% filter(switcher==T) %>%
                                   select(call_type,dt,time_zone, id_employee, dt_switch_to_remote) %>%
                                   rename(event_dt_switch_to_remote = dt_switch_to_remote,
                                          switcher_id_employee = id_employee),
                                 by = c("call_type", "dt", "time_zone")) %>%
                       group_by(switcher_id_employee, call_type,dt,time_zone) %>%
                       mutate(weight = 1/n()) %>%
                       ungroup())

event_calls <- felm(completed_calls_per_sch_hr ~ switcher + switcher : months_to_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee, call_type,dt,time_zone)   | 0 | id_employee, 
                    weight = es_full$weight,
                    data = es_full %>% mutate(switcher = ifelse(switcher==T, 1, 0), 
                                              months_to_remote = factor(floor((ceiling_date(dt, unit = "weeks") - floor_date(event_dt_switch_to_remote, unit = "weeks"))/21),
                                                                        levels = c(-1, -7, -6, -5, -4, -3, -2, 0, 1, 2, 3, 4, 5, 6))))
summary(event_calls)

bind_rows(tibble(event_time = -1,
                 coef = 0, se = 0), 
          summarise_fit(event_calls, "event") %>%
            mutate(event_time = as.numeric(str_extract(input, "\\-?[0-9]+")))) %>%
  ggplot(aes(x = 3*event_time, y = coef, ymin = coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_vline(xintercept = -1.5, linetype = "dashed") + 
  geom_hline(yintercept = 0) + 
  geom_point(color = g15c_colors[4]) + 
  geom_line(color = g15c_colors[4]) + 
  geom_ribbon(alpha=0.3, fill = g15c_colors[4]) + g15c_style + 
  labs(x = "Weeks to Switch to Remote Work", y = "Relative Calls Per Hour")
ggsave(file.path(output.path, "event_study_calls_per_hour.pdf"), width = 8, height = 4, dpi = 300)

#### .------------------------------------------------------------------- ######
####-------------  Figure A.14: Time Series of Career Outcomes -----------####
full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_month, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            sch_upskilling_min = 30*weighted.mean(sch_training_min, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_month), !is.na(sch_upskilling_min)) %>%
  ggplot(aes(x = dt_month, 
             y = sch_upskilling_min, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-02-22"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "New Skill Training") + ann_x_date + 
  geom_hline(yintercept = 0, color = "grey") 
ggsave(file.path(output.path, "covid_did_skill_training_did_reweight.pdf"), width = 8, height = 3.5, dpi = 300)

full_df %>% 
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  group_by(dt_month, `Initial Job`) %>%
  summarise(emp = n_distinct(id_employee),
            sch_coaching_min = 60*30*weighted.mean(sch_90_meeting_n>0, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  filter(!is.na(dt_month), !is.na(sch_coaching_min)) %>%
  ggplot(aes(x = dt_month, 
             y = sch_coaching_min, linetype = `Initial Job`,
             shape = `Initial Job`, color =  `Initial Job`)) + 
  geom_rect(xmin = as.Date("2020-02-22"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Week", y = "Manager One-on-One") + ann_x_date + 
  geom_hline(yintercept = 0, color = "grey") 
ggsave(file.path(output.path, "covid_did_min_one_on_one_did_reweight.pdf"), width = 8, height = 3.5, dpi = 300)


headcount %>%
  # limit to workers who were ever in our main sample
  filter(id_employee %in% c(full_df$id_employee)) %>%
  # limit to the 6-month bandwidth around the office closures
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30)) %>%
  # Limit to people who either are just promoted or not yet promoted
  filter(csr_level %in% c("Associate", "Standard") | 
           promoted_to_advanced>0) %>%
  group_by(dt, lag_call_type, time_zone, gender, age) %>%
  mutate(n_remote = sum(loc_remote),
         n_onsite = sum(loc_remote==F)) %>%
  ungroup() %>%
  mutate(weight = ifelse(loc_remote, (n_remote+n_onsite)/n_remote, (n_remote+n_onsite)/n_onsite)) %>%
  mutate(`Initial Job` = factor(loc_remote, 
                                levels = c(F, T),
                                labels = c("On-Site",
                                           "Remote"))) %>%
  mutate(promoted_to_advanced = 30*100*promoted_to_advanced) %>%
  group_by(dt_month, `Initial Job`) %>%
  summarise(count = n_distinct(id_employee),
            promoted_to_advanced= weighted.mean(promoted_to_advanced, w = weight, na.rm = T)) %>%
  ungroup() %>% 
  ggplot(aes(x = dt_month, y = promoted_to_advanced, color = `Initial Job`, shape = `Initial Job`,
             linetype = `Initial Job`)) + 
  geom_point() + geom_line() + 
  geom_rect(xmin = as.Date("2020-02-22"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_point(size=2) + geom_line(size = 0.67) +
  g15c_style + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  labs(x = "Month", y = "% Promoted") + ann_x_date + 
  geom_hline(yintercept = 0, color = "grey")
ggsave(file.path(output.path, "covid_did_promoted_to_advanced_reweight.pdf"), width = 8, height = 3.5, dpi = 300)

#### .------------------------------------------------------------------- ######
####-------------  Figure A.15: Conditional Promotion Trajectory -----------####
promo_samp <- headcount %>% 
  filter(dt_hired <= as.Date("2020-03-15"),
         dt_hired >= as.Date("2018-07-01"),
         dt_first_seen <= as.Date("2020-03-15"),
         dt_first_seen >= as.Date("2018-07-01"),
         ever_associate,
         dt <= as.Date("2020-03-15"),
         loc_remote == F | start_remote == "Start Remote")

promoted_fit <- felm(promoted_worker ~ `days_in_co_Remote0` + `days_in_co_Remote` + `days_in_co_On-Site`-1 | 0 | 0 | id_employee, 
                     data = promo_samp %>% 
                       filter(days_in_co >= 0) %>%
                       mutate(days_in_co = 28*round((floor_date(dt, unit = "week") - 
                                                       floor_date(dt_hired, unit = "week"))/28)) %>%
                       mutate(promoted_worker = 100*promoted_worker,
                              `days_in_co_Remote0` = ifelse(start_remote != "Start On-Site" & (days_in_co/7 == 0), 1, 0),
                              `days_in_co_Remote` = factor(ifelse(start_remote != "Start On-Site", days_in_co/7, 0), levels = c(0:96)),
                              `days_in_co_On-Site` = factor(ifelse(start_remote == "Start On-Site", days_in_co/7, 0), levels = c(0:96))))
summary(promoted_fit)
bind_rows(tibble(coef = coef(summary(promoted_fit))[1,1], se = 0,input = "On-Site:days_in_co0",
                 fit_type = "Promoted"),
          summarise_fit(promoted_fit, "Promoted") %>% 
            mutate(coef = coef + coef(summary(promoted_fit))[1,1])) %>% #View()
  mutate(days_in_retailer = as.numeric(str_extract(input, "[0-9]*$")),
         remote = str_extract(input, "(Remote|On-Site)"),
         `Initial Job` = factor(paste(fit_type, remote, sep = ": "),
                                levels = c("Promoted: On-Site",
                                           "Promoted: Remote"),
                                labels = c("On-Site",
                                           "Remote"))) %>% 
  filter(!is.na(days_in_retailer), days_in_retailer/4 <= 18) %>% 
  ggplot(aes(x = days_in_retailer/4, y = coef, ymin = coef - 1.96*se, ymax = coef + 1.96*se, 
             fill = `Initial Job`, group = `Initial Job`,
             linetype = `Initial Job`, shape = `Initial Job`)) + 
  g15c_style + geom_ribbon(alpha = 0.3) + #theme(legend.position="right") + 
  geom_point(aes(color = `Initial Job`, shape = `Initial Job`)) + 
  geom_hline(yintercept = 0) + geom_line(aes(color = `Initial Job`)) + 
  labs(x = "Months in Retailer", y = "% Promoted") + ann_x + ann_y + 
  scale_shape_manual(values = g15c_shapes[c(1,2,1,2)])
ggsave(file.path(output.path, sprintf("promotion_trajectory_by_remote.pdf")), width = 8, height = 5, dpi = 300)


#### .------------------------------------------------------------------- ######
#### Table A.1: Pre-Covid Productivity Diff ####
df_selection_pre_covid <- full_df %>% 
  filter(post_covid==0)
b_fit <- glm(onsite ~ msa_csr_mu_hourly_wage + cty_unemployment_rate, 
             data = df_selection_pre_covid %>% mutate(onsite = ifelse(loc_remote==F, 1, 0)),
             family = binomial())
summary(b_fit)
df_selection_pre_covid$pr_onsite <- predict(b_fit, newdata = df_selection_pre_covid %>% mutate(days_to_hire = as.numeric(dt_hired  - as.Date("2018-07-01"))), 
                                            type="response")
summary(100*df_selection_pre_covid$pr_onsite)

df_selection_pre_covid <- df_selection_pre_covid %>%
  mutate(weight = ifelse(loc_remote, 1/(1-pr_onsite), 1/(pr_onsite)),
         weight = ifelse(weight>= 20, 20, weight)) 
summary(100*df_selection_pre_covid$weight)

mu <- mean(df_selection_pre_covid %>% filter(remote==0) %>% pull(calls_per_working_hr))
std <- sqrt(var(df_selection_pre_covid %>% filter(remote==0) %>% pull(calls_per_working_hr)))
N_workers <- n_distinct(df_selection_pre_covid %>% pull(id_employee))
N_days <- nrow(df_selection_pre_covid)
N_remote_workers <- n_distinct(df_selection_pre_covid %>% filter(loc_remote==T) %>% pull(id_employee))
N_onsite_workers <- n_distinct(df_selection_pre_covid %>% filter(loc_remote==F) %>% pull(id_employee))

mu_wtd <- weighted.mean(df_selection_pre_covid %>% filter(remote==0) %>%pull(calls_per_working_hr), w = df_selection_pre_covid %>% filter(remote==0) %>%pull(weight))
std_wtd <- sqrt(weighted.mean((df_selection_pre_covid %>% pull(calls_per_working_hr)-mu_wtd)^2, w = df_selection_pre_covid$weight))
mu_wtd_childcare <- weighted.mean(df_selection_pre_covid %>% filter(remote==0) %>%filter(!is.na(child_caregiver)) %>% pull(calls_per_working_hr), w = df_selection_pre_covid %>% filter(remote==0) %>%filter(!is.na(child_caregiver)) %>% pull(weight))
std_wtd_childcare <- sqrt(weighted.mean((df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(calls_per_working_hr)-mu_wtd)^2, w = df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(weight)))

raw_selection <- felm(calls_per_working_hr ~ remote | 0 | 0 | id_employee,
                      data = df_selection_pre_covid)
selection_dem <- felm(calls_per_working_hr ~ remote | paste(dt,time_zone,call_type) | 0 | id_employee,
                      data = df_selection_pre_covid)
selection <- felm(calls_per_working_hr ~ remote | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee,
                  data = df_selection_pre_covid)
selection_control <- felm(calls_per_working_hr ~ remote + entry_pay_at_location +  msa_csr_mu_hourly_wage + cty_unemployment_rate | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                          data = df_selection_pre_covid)
selection_control_childcare <- felm(calls_per_working_hr ~ remote +  entry_pay_at_location + msa_csr_mu_hourly_wage + cty_unemployment_rate + d_mother + d_father | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                                    data = df_selection_pre_covid)
selection_reweight <- felm(calls_per_working_hr ~ remote  + entry_pay_at_location | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                           weight = df_selection_pre_covid %>% filter(!is.na(weight)) %>% pull(weight),
                           data = df_selection_pre_covid %>% filter(!is.na(weight)))
selection_reweight_childcare <- felm(calls_per_working_hr ~ remote +d_mother + d_father + entry_pay_at_location | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                                     weight = df_selection_pre_covid %>% filter(!is.na(weight)) %>% pull(weight),
                                     data = df_selection_pre_covid %>% filter(!is.na(weight)))

stargazer(raw_selection,
          selection_dem,
          selection,
          selection_control,
          selection_control_childcare,
          selection_reweight,
          selection_reweight_childcare,
          type = "latex",
          digits = 2,
          omit = c("(Intercept)", "Constant"),
          covariate.labels = c("Chose Remote Job", "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Unemployment Rate in MSA",
                               "Mother", "Father"),
          omit.stat = c("adj.rsq", "rsq", "ser", "N", "F"),
          dep.var.labels = c("Calls per Hour"),
          #column.labels = c("", "Propensity-Score Weights"),
          #column.separate = c(4,2),
          table.layout ="-dc#-t-a-s-",
          float = F,
          out = file.path(output.path, "selection_pre_covid_calls.tex"),
          add.lines = list(c("Pre-Mean On-Site", 
                             sprintf("%2.2f", mu),sprintf("%2.2f", mu),sprintf("%2.2f", mu),sprintf("%2.2f", mu),
                             sprintf("%2.2f", mean(selection_control_childcare$response)), 
                             sprintf("%2.2f", mu_wtd), sprintf("%2.2f", mu_wtd_childcare)), 
                           c("", "", "", ""),
                           c("Chose Remote in \\%", 
                             paste0(sprintf("%2.2f", 100*coef(raw_selection)["remote"]/mu), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_dem)["remote"]/mu), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection)["remote"]/mu), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_control)["remote"]/mu), "\\%"), 
                             paste0(sprintf("%2.2f", 100*coef(selection_control_childcare)["remote"]/mean(selection_control_childcare$response)), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_reweight)["remote"]/mu_wtd), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_reweight_childcare)["remote"]/mu_wtd_childcare), "\\%")),
                           c("",
                             paste0(sprintf("(%2.2f)", 100*coef(summary(raw_selection))["remote",2]/mu), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_dem))["remote",2]/mu), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection))["remote",2]/mu), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_control))["remote", 2]/mu), ""), 
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_control_childcare))["remote", 2]/mean(selection_control_childcare$response)), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_reweight))["remote", 2]/mu_wtd), ""), 
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_reweight_childcare))["remote", 2]/mu_wtd_childcare), "")),
                           #c("\\hline", "", "", "", "", "", ""),
                           c("", "", "", ""),
                           c("Age x Gender FE", "",  "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "", "", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("", "", "", ""),
                           c("Propensity Weights", "", "", "", "", "", "$\\checkmark$", "$\\checkmark$"),
                           c("", "", "", ""),
                           c("\\# Workers", 
                             N_workers,
                             N_workers,
                             N_workers,
                             N_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct(),
                             N_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# Remote Workers",
                             N_remote_workers,
                             N_remote_workers,
                             N_remote_workers,
                             N_remote_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==T) %>% pull(id_employee) %>% n_distinct(),
                             N_remote_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==T) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# On-site Workers", 
                             N_onsite_workers,
                             N_onsite_workers,
                             N_onsite_workers,
                             N_onsite_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==F) %>% pull(id_employee) %>% n_distinct(),
                             N_onsite_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==F) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# Days", 
                             N_days,
                             N_days,
                             N_days,
                             N_days,
                             length(selection_control_childcare$response),
                             N_days,
                             length(selection_control_childcare$response))))


#### .------------------------------------------------------------------- ######
#### Table A.2: Pre-Covid $14/hour Locations Productivity Diff ####
df_selection_pre_covid_14 <- full_df %>% filter(post_covid==0, entry_pay_at_location==14)
b_fit <- glm(onsite ~ msa_csr_mu_hourly_wage + cty_unemployment_rate, 
             data = df_selection_pre_covid_14 %>% mutate(onsite = ifelse(loc_remote==F, 1, 0)),
             family = binomial())
summary(b_fit)
df_selection_pre_covid_14$pr_onsite <- predict(b_fit, newdata = df_selection_pre_covid_14 %>% mutate(days_to_hire = as.numeric(dt_hired  - as.Date("2018-07-01"))), 
                                            type="response")
summary(100*df_selection_pre_covid_14$pr_onsite)

df_selection_pre_covid_14 <- df_selection_pre_covid_14 %>%
  mutate(weight = ifelse(loc_remote, 1/(1-pr_onsite), 1/(pr_onsite)),
         weight = ifelse(weight>= 20, 20, weight)) 
summary(100*df_selection_pre_covid_14$weight)

mu_14 <- mean(df_selection_pre_covid_14 %>% filter(remote==0) %>% pull(calls_per_working_hr))
std_14 <- sqrt(var(df_selection_pre_covid_14 %>% filter(remote==0) %>% pull(calls_per_working_hr)))
N_14_workers <- n_distinct(df_selection_pre_covid_14 %>% pull(id_employee))
N_14_days <- nrow(df_selection_pre_covid_14)
N_14_remote_workers <- n_distinct(df_selection_pre_covid_14 %>% filter(loc_remote==T) %>% pull(id_employee))
N_14_onsite_workers <- n_distinct(df_selection_pre_covid_14 %>% filter(loc_remote==F) %>% pull(id_employee))

mu_14_wtd <- weighted.mean(df_selection_pre_covid_14 %>% filter(remote==0) %>%pull(calls_per_working_hr), w = df_selection_pre_covid_14 %>% filter(remote==0) %>%pull(weight))
std_14_wtd <- sqrt(weighted.mean((df_selection_pre_covid_14 %>% pull(calls_per_working_hr)-mu_14_wtd)^2, w = df_selection_pre_covid_14$weight))
mu_14_wtd_childcare <- weighted.mean(df_selection_pre_covid_14 %>% filter(remote==0) %>%filter(!is.na(child_caregiver)) %>% pull(calls_per_working_hr), w = df_selection_pre_covid_14 %>% filter(remote==0) %>%filter(!is.na(child_caregiver)) %>% pull(weight))
std_14_wtd_childcare <- sqrt(weighted.mean((df_selection_pre_covid_14 %>% filter(!is.na(child_caregiver)) %>% pull(calls_per_working_hr)-mu_14_wtd)^2, w = df_selection_pre_covid_14 %>% filter(!is.na(child_caregiver)) %>% pull(weight)))

raw_selection <- felm(calls_per_working_hr ~ remote | 0 | 0 | id_employee,
                      data = df_selection_pre_covid_14)
selection_dem <- felm(calls_per_working_hr ~ remote | paste(dt,time_zone,call_type) | 0 | id_employee,
                      data = df_selection_pre_covid_14)
selection <- felm(calls_per_working_hr ~ remote | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee,
                  data = df_selection_pre_covid_14)
selection_control <- felm(calls_per_working_hr ~ remote  +  msa_csr_mu_hourly_wage + cty_unemployment_rate | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                          data = df_selection_pre_covid_14)
selection_control_childcare <- felm(calls_per_working_hr ~ remote  + msa_csr_mu_hourly_wage + cty_unemployment_rate + d_mother + d_father | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                                    data = df_selection_pre_covid_14)
selection_reweight <- felm(calls_per_working_hr ~ remote   | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                           weight = df_selection_pre_covid_14 %>% filter(!is.na(weight)) %>% pull(weight),
                           data = df_selection_pre_covid_14 %>% filter(!is.na(weight)))
selection_reweight_childcare <- felm(calls_per_working_hr ~ remote +d_mother + d_father  | paste(dt,time_zone,call_type) + paste(age,gender) | 0 | id_employee, 
                                     weight = df_selection_pre_covid_14 %>% filter(!is.na(weight)) %>% pull(weight),
                                     data = df_selection_pre_covid_14 %>% filter(!is.na(weight)))

stargazer(raw_selection,
          selection_dem,
          selection,
          selection_control,
          selection_control_childcare,
          selection_reweight,
          selection_reweight_childcare,
          type = "latex",
          digits = 2,
          omit = c("(Intercept)", "Constant"),
          covariate.labels = c("Chose Remote Job", 
                               "Local Outside Option Pay in MSA",
                               "Unemployment Rate in MSA",
                               "Mother", "Father"),
          omit.stat = c("adj.rsq", "rsq", "ser", "N", "F"),
          dep.var.labels = c("Calls per Hour"),
          #column.labels = c("", "Propensity-Score Weights"),
          #column.separate = c(4,2),
          table.layout ="-dc#-t-a-s-",
          float = F,
          out = file.path(output.path, "selection_pre_covid_calls_14hr.tex"),
          add.lines = list(c("Pre-Mean On-Site", 
                             sprintf("%2.2f", mu_14),sprintf("%2.2f", mu_14),sprintf("%2.2f", mu_14),sprintf("%2.2f", mu_14),
                             sprintf("%2.2f", mean(selection_control_childcare$response)), 
                             sprintf("%2.2f", mu_14_wtd), sprintf("%2.2f", mu_14_wtd_childcare)), 
                           c("", "", "", ""),
                           c("Chose Remote in \\%", 
                             paste0(sprintf("%2.2f", 100*coef(raw_selection)["remote"]/mu_14), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_dem)["remote"]/mu_14), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection)["remote"]/mu_14), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_control)["remote"]/mu_14), "\\%"), 
                             paste0(sprintf("%2.2f", 100*coef(selection_control_childcare)["remote"]/mean(selection_control_childcare$response)), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_reweight)["remote"]/mu_14_wtd), "\\%"),
                             paste0(sprintf("%2.2f", 100*coef(selection_reweight_childcare)["remote"]/mu_14_wtd_childcare), "\\%")),
                           c("",
                             paste0(sprintf("(%2.2f)", 100*coef(summary(raw_selection))["remote",2]/mu_14), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_dem))["remote",2]/mu_14), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection))["remote",2]/mu_14), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_control))["remote", 2]/mu_14), ""), 
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_control_childcare))["remote", 2]/mean(selection_control_childcare$response)), ""),
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_reweight))["remote", 2]/mu_14_wtd), ""), 
                             paste0(sprintf("(%2.2f)", 100*coef(summary(selection_reweight_childcare))["remote", 2]/mu_14_wtd_childcare), "")),
                           #c("\\hline", "", "", "", "", "", ""),
                           c("", "", "", ""),
                           c("Age x Gender FE", "",  "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$","$\\checkmark$"),
                           c("Call Queue FE", "", "", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("", "", "", ""),
                           c("Propensity Weights", "", "", "", "", "", "$\\checkmark$", "$\\checkmark$"),
                           c("", "", "", ""),
                           c("\\# Workers", 
                             N_14_workers,
                             N_14_workers,
                             N_14_workers,
                             N_14_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct(),
                             N_14_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# Remote Workers",
                             N_14_remote_workers,
                             N_14_remote_workers,
                             N_14_remote_workers,
                             N_14_remote_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==T) %>% pull(id_employee) %>% n_distinct(),
                             N_14_remote_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==T) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# On-site Workers", 
                             N_14_onsite_workers,
                             N_14_onsite_workers,
                             N_14_onsite_workers,
                             N_14_onsite_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==F) %>% pull(id_employee) %>% n_distinct(),
                             N_14_onsite_workers,
                             df_selection_pre_covid %>% filter(!is.na(child_caregiver), loc_remote==F) %>% pull(id_employee) %>% n_distinct()),
                           c("\\# Days", 
                             N_14_days,
                             N_14_days,
                             N_14_days,
                             N_14_days,
                             length(selection_control_childcare$response),
                             N_14_days,
                             length(selection_control_childcare$response))))



#### .------------------------------------------------------------------- ######
#### Table A.4: Quits ####
headcount_samp <- headcount %>%
  filter(id_employee %in% unique(full_df$id_employee)) %>%
  filter(start_remote=="Start Remote" | loc_remote == F,
         dt_hired < as.Date("2020-03-15"),
         dt_hired >= as.Date("2018-07-01")) %>%
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30))

term_raw <- felm(terminated ~ post_covid* onsite | 0 | 0 | id_employee, 
                 headcount_samp %>%  
                   filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                   group_by(post_covid, id_employee, dt_week, onsite) %>%
                   summarise(terminated = 100*max(terminated)) %>%
                   ungroup())
term_cond <- felm(terminated ~ post_covid: onsite + onsite | paste(dt_week, time_zone, csr_level) | 0 | id_employee, 
                  headcount_samp %>%  
                    filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                    group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                    summarise(terminated = 100*max(terminated)) %>%
                    ungroup())
fired_raw <- felm(term_fired ~ post_covid* onsite | 0 | 0 | id_employee, 
                  headcount_samp %>%  
                    filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                    group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                    summarise(term_fired = 100*max(term_fired)) %>%
                    ungroup())
fired_cond <- felm(term_fired ~ post_covid: onsite + onsite| paste(dt_week, time_zone, csr_level) | 0 | id_employee, 
                   headcount_samp %>%  
                     filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                     group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                     summarise(term_fired = 100*max(term_fired)) %>%
                     ungroup())
quit_raw <- felm(term_quit ~ post_covid* onsite | 0 | 0 | id_employee, 
                 headcount_samp %>%  
                   filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                   group_by(post_covid, id_employee, dt_week, onsite) %>%
                   summarise(term_quit = 100*max(term_quit)) %>%
                   ungroup())
quit_cond <- felm(term_quit ~ post_covid: onsite + onsite | paste(dt_week, time_zone, csr_level) | 0 | id_employee, 
                  headcount_samp %>%  
                    filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                    group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                    summarise(term_quit = 100*max(term_quit)) %>%
                    ungroup())
quit_personal_raw <- felm(term_quit_personal ~ post_covid* onsite | 0 | 0 | id_employee, 
                          headcount_samp %>%  
                            filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                            group_by(post_covid, id_employee, dt_week, onsite) %>%
                            summarise(term_quit_personal = 100*max(term_quit_personal)) %>%
                            ungroup())
quit_personal_cond <- felm(term_quit_personal ~ post_covid: onsite + onsite | paste(dt_week, time_zone, csr_level) | 0 | id_employee, 
                           headcount_samp %>%  
                             filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                             group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                             summarise(term_quit_personal = 100*max(term_quit_personal)) %>%
                             ungroup())

quit_other_raw <- felm(term_quit_other ~ post_covid* onsite | 0 | 0 | id_employee, 
                       headcount_samp %>%  
                         filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                         group_by(post_covid, id_employee, dt_week, onsite) %>%
                         summarise(term_quit_other = 100*max(term_quit - term_quit_personal)) %>%
                         ungroup())
quit_other_cond <- felm(term_quit_other ~ post_covid: onsite + onsite | paste(dt_week, time_zone, csr_level) | 0 | id_employee, 
                        headcount_samp %>%  
                          filter(dt>= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
                          group_by(post_covid, id_employee, dt_week, time_zone, csr_level, onsite) %>%
                          summarise(term_quit_other = 100*max(term_quit - term_quit_personal)) %>%
                          ungroup())

stargazer(term_raw, term_cond,  fired_raw, fired_cond,
          quit_raw, quit_cond,  
          quit_personal_raw, quit_personal_cond, 
          quit_other_raw, quit_other_cond,
          keep = paste0("^", c("post_covid:onsite",
                               "onsite", "post_covid"), "$"),
          order = paste0("^", c("post_covid:onsite",
                                "onsite", "post_covid"), "$"),
          covariate.labels = c("Initially On-site x Post", "Initially On-site", "Post"),
          dep.var.labels = c("Turnover", "Fired", "All Quits", "For Personal", "Other"),
          column.labels =  c("", "", "", "Reasons", "Quits"),
          column.separate = c(2, 2, 2, 2, 2),
          digits = 2, 
          table.layout ="-dc#-t-as-",
          float = F,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          out = file.path(output.path, "covid_did_donut_quit.tex"),
          add.lines = list(c("Dependent Mean", 
                             sprintf("%2.2f", c(mean(term_raw$response),
                                                mean(term_cond$response),
                                                mean(fired_raw$response),
                                                mean(fired_cond$response),
                                                mean(quit_raw$response),
                                                mean(quit_cond$response),
                                                mean(quit_personal_raw$response),
                                                mean(quit_personal_cond$response),
                                                mean(quit_other_raw$response),
                                                mean(quit_other_cond$response)))),
                           c("", "", ""),
                           c("Week x Time-Zone x Call Level", rep(c("", "\\checkmark"), 6)),
                           c("", "", ""),
                           c("\\# Workers", 
                             rep(format(n_distinct(term_cond$clustervar$id_employee), big.mark = ","), 12)),
                           c("\\# Initially On-site", 
                             rep(format(n_distinct(headcount_samp %>% filter(onsite==1) %>% pull(id_employee)), big.mark = ","), 12)),
                           c("\\# Already Remote", 
                             rep(format(n_distinct(headcount_samp %>% filter(onsite==0) %>% pull(id_employee)), big.mark = ","), 12)),
                           c("\\# Worker Weeks", 
                             rep(format(term_cond$N, big.mark = ","),12))))




#### .------------------------------------------------------------------- ######
#### Table A.5: No Donut ####
raw <- felm(calls_per_working_hr ~ post_covid : onsite + onsite  + post_covid |   0 | 0 | id_employee, data =full_df)
dem <- felm(calls_per_working_hr ~ post_covid : onsite + onsite   |   paste(post_covid,female,age) | 0 | id_employee, data =full_df)
queue <- felm(calls_per_working_hr ~ post_covid : onsite + onsite    |paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df)
indiv_queue <- felm(calls_per_working_hr ~ post_covid : onsite  | paste(post_covid,female,age) + id_employee + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df)
indiv_queue_covid <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + covid_deaths_per_100k    | id_employee + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df)
indiv_queue_covid_child_caregiver <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + covid_deaths_per_100k + d_father:post_covid + d_mother:post_covid | id_employee + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>% filter(!is.na(age)))

N_workers <- full_df %>%  pull(id_employee) %>% n_distinct()
N_onsite_workers <- full_df %>%  filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- full_df %>%  filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- full_df %>%  filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- full_df %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- full_df %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- full_df %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_pre_onsite_ch <- full_df %>% filter(post_covid==0,onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(raw,
          dem,
          queue,
          indiv_queue,
          indiv_queue_covid,
          indiv_queue_covid_child_caregiver,
          type = "latex",
          digits =2,
          omit.stat = c("adj.rsq", "ser", "N", "rsq", "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Initially On-Site x Post", "Initially On-Site",
                               "Post",
                               "County Covid Cases/10K",
                               "County Covid Deaths/100K",
                               "Mother x Post",
                               "Father x Post"),
          keep =  paste0("^", c("post_covid:onsite", "onsite", "post_covid",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "post_covid:d_mother",
                                "post_covid:d_father"),"$"),
          order = paste0("^", c("post_covid:onsite", "onsite", "post_covid",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "post_covid:d_mother",
                                "post_covid:d_father"), "$"),
          add.lines = list(c("Pre Dependent Mean On-Site", sprintf("%2.2f",
                                                                   c(mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(raw)["post_covid:onsite"]/mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(dem)["post_covid:onsite"]/mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue)["post_covid:onsite"]/mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(indiv_queue)["post_covid:onsite"]/mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid)["post_covid:onsite"]/mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid_child_caregiver)["post_covid:onsite"]/mu_pre_onsite_ch, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["post_covid:onsite",2]/mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["post_covid:onsite",2]/mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["post_covid:onsite",2]/mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue))["post_covid:onsite",2]/mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid))["post_covid:onsite",2]/mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid_child_caregiver))["post_covid:onsite",2]/mu_pre_onsite_ch, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Worker FE", "","", "","$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 5),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 5),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 4),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(indiv_queue$N, big.mark = ","),
                             format(indiv_queue_covid$N, big.mark = ","),
                             format(indiv_queue_covid_child_caregiver$N, big.mark = ","))),
          table.layout ="-dc#-t-a-s-",
          float = F,
          out = file.path(output.path, "covid_did.tex"))

#### .------------------------------------------------------------------- ######
#### Table A.6: DiD $14/hour Locations ####
full_df_14 <- full_df %>%
  filter(entry_pay_at_location==14)
raw <- felm(calls_per_working_hr ~ post_covid : onsite + onsite  + post_covid |   0 | 0 | id_employee, data =full_df_14 %>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
dem <- felm(calls_per_working_hr ~ post_covid : onsite + onsite   |   paste(post_covid,female,age)  | 0 | id_employee, data =full_df_14%>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
queue <- felm(calls_per_working_hr ~ post_covid : onsite + onsite    |  paste(post_covid,female,age) + paste(dt, time_zone, call_type)| 0 | id_employee, data =full_df_14 %>%
                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df_14 %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue_covid <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k     | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df_14 %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue_covid_child_caregiver <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + d_father:post_covid + d_mother:post_covid  | id_employee + paste(dt, time_zone, call_type)+paste(post_covid,female,age) | 0 | id_employee, data =full_df_14 %>%
                                       filter(post_covid == 0 | dt >= as.Date("2020-04-06"))) #  + covid_deaths_per_100k
indiv_queue_covid_unemp <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + msa_unemployment_rate + post_covid:msa_unemployment_rate    | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df_14 %>%
                                  filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

N_workers <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_pre_onsite_ch <- full_df_14 %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(raw,
          dem,
          queue,
          indiv_queue,
          indiv_queue_covid,
          indiv_queue_covid_child_caregiver,
          digits = 2,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Initially On-Site x Post", "Initially On-Site",
                               "Post",
                               "County Covid Cases/10K",
                               "Mother x Post",
                               "Father x Post"),
          keep =  paste0("^", c("post_covid:onsite", "onsite", "post_covid",
                                "covid_cases_per_10k",
                                "post_covid:d_mother",
                                "post_covid:d_father"),"$"),
          order = paste0("^", c("post_covid:onsite", "onsite", "post_covid",
                                "covid_cases_per_10k",
                                "post_covid:d_mother",
                                "post_covid:d_father"), "$"),
          add.lines = list(c("Pre Dependent Mean On-Site", sprintf("%2.2f",
                                                                   c(mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(raw)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(dem)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid_child_caregiver)["post_covid:onsite"]/mu_pre_onsite_ch, 1), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid_child_caregiver))["post_covid:onsite",2]/mu_pre_onsite_ch, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Worker FE", "","","", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 5),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 5),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 5),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(indiv_queue$N, big.mark = ","),
                             format(indiv_queue_covid$N, big.mark = ","),
                             format(indiv_queue_covid_child_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_14hr.tex"))



#### .------------------------------------------------------------------- ######
#### Table A.7: Schedule Controls ####
pref <- felm(calls_per_working_hr ~ post_covid : onsite         |  id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
               filter(post_covid == 0 | dt >= as.Date("2020-04-06"),
                      !is.na(sch_call_work_min)))
pref_plus_call_min <- felm(calls_per_working_hr ~ post_covid : onsite         | round(sch_call_work_min) + id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_call_email <- felm(calls_per_working_hr ~ post_covid : onsite         | round(sch_call_work_min) + round(sch_email_min) + id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                               filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_call_email_meeting <- felm(calls_per_working_hr ~ post_covid : onsite         | round(sch_team_huddle_min) + round(sch_call_work_min) + round(sch_email_min) + id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                       filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_call_email_meeting_other <- felm(calls_per_working_hr ~ post_covid : onsite         | round(sch_other) + round(sch_team_huddle_min) + round(sch_call_work_min) + round(sch_email_min) + id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%
                                             mutate(sch_other = sch_tot_scheduled_min - sch_team_huddle_min - sch_call_min - sch_email_min))

N_workers <- full_df %>% 
  filter(!is.na(sch_call_work_min), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- full_df %>% 
  filter(!is.na(sch_call_work_min),post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- full_df %>% 
  filter(!is.na(sch_call_work_min),post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- full_df %>% 
  filter(!is.na(sch_call_work_min),post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

stargazer(pref,
          pref_plus_call_min,
          pref_plus_call_email,
          pref_plus_call_email_meeting,
          pref_plus_call_email_meeting_other,
          digits=2,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N", "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Initially On-Site x Post", 
                               "Initially On-Site",
                               "Post"),
          #keep =  paste0("^", c("post_covid:onsite", "onsite", "post_covid"),"$"),
          #order = paste0("^", c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines = list(c("Initially On-Site x Post in \\%", 
                             paste0("",sprintf("%2.1f", round(100*coef(pref)["post_covid:onsite"]/mu_pre_onsite, 1)), "\\%"),
                             paste0("",sprintf("%2.1f",round(100*coef(pref_plus_call_min)["post_covid:onsite"]/mu_pre_onsite, 1)), "\\%"),
                             paste0("",sprintf("%2.1f",round(100*coef(pref_plus_call_email)["post_covid:onsite"]/mu_pre_onsite, 1)), "\\%"),
                             paste0("",sprintf("%2.1f",round(100*coef(pref_plus_call_email_meeting)["post_covid:onsite"]/mu_pre_onsite, 1)), "\\%"),
                             paste0("",sprintf("%2.1f",round(100*coef(pref_plus_call_email_meeting_other)["post_covid:onsite"]/mu_pre_onsite, 1)), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(pref))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pref_plus_call_min))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pref_plus_call_email))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pref_plus_call_email_meeting))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pref_plus_call_email_meeting_other))["post_covid:onsite",2]/mu_pre_onsite, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Preferred", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Call Min. FE", "","$\\checkmark$","$\\checkmark$","$\\checkmark$", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Email Min. FE", "","","$\\checkmark$","$\\checkmark$","$\\checkmark$", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Meeting Min. FE", "","","","$\\checkmark$","$\\checkmark$", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Other Min. FE", "","","","","$\\checkmark$", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 5),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(pref$N, big.mark = ","),
                             format(pref_plus_call_min$N, big.mark = ","),
                             format(pref_plus_call_email$N, big.mark = ","),
                             format(pref_plus_call_email_meeting$N, big.mark = ","),
                             format(pref_plus_call_email_meeting_other$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_schedule_fe.tex"))


#### .------------------------------------------------------------------- ######
#### Table A.8: DiD MSA Controls ####
pref <- felm(calls_per_working_hr ~ post_covid : onsite       | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
               filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_covid <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + covid_deaths_per_100k     | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_loc_q <- felm(calls_per_working_hr ~ post_covid : onsite    + covid_cases_per_10k + covid_deaths_per_100k + msa_csr_pct_jobs    | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          mutate(msa_csr_pct_jobs = ifelse(is.na(msa_csr_pct_jobs), state_csr_pct_jobs, msa_csr_pct_jobs)) %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pref_plus_unemp <- felm(calls_per_working_hr ~ post_covid : onsite    + covid_cases_per_10k + covid_deaths_per_100k + msa_csr_pct_jobs  + msa_unemployment_rate  | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          mutate(msa_csr_pct_jobs = ifelse(is.na(msa_csr_pct_jobs), state_csr_pct_jobs, msa_csr_pct_jobs)) %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

N_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
stargazer(pref,
          pref_plus_covid,
          pref_plus_loc_q,
          pref_plus_unemp,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Initially On-Site x Post",
                               "Covid-19 Cases/10K",
                               "Covid-19 Deaths/100K",
                               "\\% In Customer Service",
                               "\\% Unemployed"),
          keep =  paste0("^", c("post_covid:onsite",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "msa_csr_pct_jobs",
                                "msa_unemployment_rate"),"$"),
          order = paste0("^", c("post_covid:onsite",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "msa_csr_pct_jobs",
                                "msa_unemployment_rate"), "$"),
          add.lines = list(c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(pref)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(pref_plus_covid)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(pref_plus_unemp)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(pref_plus_loc_q)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(pref))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_covid))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_unemp))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_loc_q))["post_covid:onsite",2]/mu_pre_onsite, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Preferred", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 5)),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 5)),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 5)),
                           c("\\# Worker Days", 
                             format(pref$N, big.mark = ","),
                             format(pref_plus_covid$N, big.mark = ","),
                             format(pref_plus_unemp$N, big.mark = ","),
                             format(pref_plus_loc_q$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_msa_controls.tex"))

#### .------------------------------------------------------------------- ######
#### Table A.9: DiD vs Pre-Covid Switchers ####
hired_on_site_did <- headcount %>%
  filter(dt_hired < as.Date("2020-03-15"),
         start_remote != "Start Remote",
         completed_calls_per_sch_hr <= 15, completed_calls_per_sch_hr>0,
         dt <= as.Date("2020-04-06")+6*30,
         dt >= as.Date("2020-03-15")-6*30) %>%
  mutate(hired_pre = ifelse(dt_hired <= as.Date("2018-01-01"), 1, 0),
         post = ifelse(dt > as.Date("2020-03-15"), 1, 0)) %>%
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%
  mutate(calls_per_working_hr = completed_calls_per_sch_hr) %>%
  # Keep the remote observations of pre-covid switchers not their on-site observations
  group_by(id_employee) %>%
  filter(any(onsite==0) == F | onsite == 0) %>% 
  ungroup() 


raw <- felm(calls_per_working_hr ~ post_covid : onsite + onsite  + post_covid |   0 | 0 | id_employee, data =hired_on_site_did %>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
dem <- felm(calls_per_working_hr ~ post_covid : onsite + onsite   |   paste(post_covid,female,age)  | 0 | id_employee, data =hired_on_site_did%>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
queue <- felm(calls_per_working_hr ~ post_covid : onsite + onsite    |  paste(post_covid,female,age) + paste(dt, time_zone, call_type)| 0 | id_employee, data =hired_on_site_did %>%
                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =hired_on_site_did %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue_covid <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k     | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =hired_on_site_did %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue_hire_spot <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k      | id_employee +  paste(post_covid,hire_spot) + paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =hired_on_site_did %>%
                                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
indiv_queue_covid_child_caregiver <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + d_father:post_covid + d_mother:post_covid  | id_employee + paste(post_covid,hire_spot) + paste(dt, time_zone, call_type)+paste(post_covid,female,age) | 0 | id_employee, data =hired_on_site_did %>%
                                       filter(post_covid == 0 | dt >= as.Date("2020-04-06"))) 

N_workers <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_pre_onsite_ch <- hired_on_site_did %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(indiv_queue,
          indiv_queue_covid,
          indiv_queue_hire_spot,
          indiv_queue_covid_child_caregiver,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
           keep =  paste0("^", c("post_covid:onsite",
                                "covid_cases_per_10k",
                                "d_mother.post_covid",
                                "d_father.post_covid",
                                "post_covid.d_mother",
                                "post_covid.d_father"),"$"),
          covariate.labels = c("Initially On-Site x Post", 
                               "County Covid Cases/10K",
                               "Mother x Post",
                               "Father x Post"),
          order = paste0("^", c("post_covid:onsite", 
                                "covid_cases_per_10k",
                                "d_mother.post_covid",
                                "d_father.post_covid",
                                "post_covid.d_mother",
                                "post_covid.d_father"), "$"),
          add.lines = list(c("Pre Dependent Mean On-Site", sprintf("%2.1f",
                                                                   c(mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite,
                                                                     mu_pre_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(indiv_queue)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue_hire_spot)["post_covid:onsite"]/mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(indiv_queue_covid_child_caregiver)["post_covid:onsite"]/mu_pre_onsite_ch, 1), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_hire_spot))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid_child_caregiver))["post_covid:onsite",2]/mu_pre_onsite_ch, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE",  "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE",  "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Worker FE",  "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Hired Location x Post FE", "", "", "$\\checkmark$","$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 3),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 3),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 3),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(indiv_queue$N, big.mark = ","),
                             format(indiv_queue_covid$N, big.mark = ","),
                             format(indiv_queue_hire_spot$N, big.mark = ","),
                             format(indiv_queue_covid_child_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_pre_covid_switcher.tex"))

#### .------------------------------------------------------------------- ######
### Table A.10 Robustness Samples ####
calls <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg <- felm(csat_avg ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                   filter(!is.na(pct_on_phone),post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_avg <- felm(pct_2day_call_back ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                   filter(!is.na(pct_on_phone),post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success <- felm(drr2_success_per_hour ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                       filter(!is.na(pct_on_phone),post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
calls_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
calls_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()



calls_csat <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                     filter(!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")))
pct_on_phone_csat <- felm(pct_on_phone ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(!is.na(csat_avg),post_covid == 0 | dt >= as.Date("2020-04-06")))
complete_call_avg_duration_csat <- felm(complete_call_avg_duration ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                          filter(!is.na(csat_avg),post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_avg_csat <- felm(pct_2day_call_back ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                        filter(!is.na(csat_avg),post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_csat <- felm(drr2_success_per_hour ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(!is.na(csat_avg),post_covid == 0 | dt >= as.Date("2020-04-06")))

csat_calls_N_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_calls_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_calls_N_remote_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_calls_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg),!is.na(calls_per_working_hr), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

csat_pct_on_phone_N_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_pct_on_phone_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_pct_on_phone_N_remote_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_pct_on_phone_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()

csat_complete_call_avg_duration_N_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_complete_call_avg_duration_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_complete_call_avg_duration_N_remote_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_complete_call_avg_duration_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg),!is.na(csat_avg),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()

csat_drr2_avg_N_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_drr2_avg_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_drr2_avg_N_remote_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

csat_call_success_N_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_call_success_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_call_success_N_remote_workers <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_call_success_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(calls,
          calls_csat,
          drr2_avg,
          drr2_avg_csat,
          call_success,
          call_success_csat,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Scheduled Hour",  "\\% Call Back in 2 Days",
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially On-Site x Post", "Initially On-Site",
                               "Post"),
          table.layout ="-d#-t-as-",
          float = F,
          keep =  paste0("^", c("post_covid:onsite", "onsite", "post_covid"),"$"),
          order = paste0("^", c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines = list(c("Sample: Time-Use", "\\checkmark", "", "\\checkmark", "",  "\\checkmark", ""),
                           c("Sample: Satisfaction", "", "\\checkmark", "", "\\checkmark", "", "\\checkmark", ""),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Pre Mean On-Site", sprintf("%2.1f",
                                                         c(calls_mu_pre_onsite,
                                                           csat_calls_mu_pre_onsite,
                                                           drr2_avg_mu_pre_onsite,
                                                           csat_drr2_avg_mu_pre_onsite,
                                                           call_success_mu_pre_onsite,
                                                           csat_call_success_mu_pre_onsite))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(calls)["post_covid:onsite"]/calls_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(calls_csat)["post_covid:onsite"]/csat_calls_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_avg)["post_covid:onsite"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_avg_csat)["post_covid:onsite"]/csat_drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(call_success)["post_covid:onsite"]/call_success_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(call_success_csat)["post_covid:onsite"]/csat_call_success_mu_pre_onsite, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(calls))["post_covid:onsite",2]/calls_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(calls_csat))["post_covid:onsite",2]/csat_calls_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_avg))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_avg_csat))["post_covid:onsite",2]/csat_drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success))["post_covid:onsite",2]/call_success_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(call_success_csat))["post_covid:onsite",2]/csat_call_success_mu_pre_onsite, 1))),
                           c("", "", "", "", ""),
                           c("Preferred Controls", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_N_workers,
                                      csat_calls_N_workers,
                                      drr2_avg_N_workers,
                                      csat_drr2_avg_N_workers,
                                      call_success_N_workers,
                                      csat_call_success_N_workers), big.mark = ",")),
                           c("\\# Initially On-site", 
                             format(c(calls_N_onsite_workers,
                                      csat_calls_N_onsite_workers,
                                      drr2_avg_N_onsite_workers,
                                      csat_drr2_avg_N_onsite_workers,
                                      call_success_N_onsite_workers,
                                      csat_call_success_N_onsite_workers), big.mark = ",")),
                           c("\\# Already Remote",format(c(calls_N_remote_workers,
                                                           csat_calls_N_remote_workers,
                                                           drr2_avg_N_remote_workers,
                                                           csat_drr2_avg_N_remote_workers,
                                                           call_success_N_remote_workers,
                                                           csat_call_success_N_remote_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(calls$N, big.mark = ","),
                             format(calls_csat$N, big.mark = ","),
                             format(drr2_avg$N, big.mark = ","),
                             format(drr2_avg_csat$N, big.mark = ","),
                             format(call_success$N, big.mark = ","),
                             format(call_success_csat$N, big.mark = ",")),
                           c("", "", "", "")),
          out = file.path(output.path, "covid_did_donut_aux_measures_robust_sample.tex"))

#### .------------------------------------------------------------------- ######
### Table A.11 Continuous Tenure Table ####
call_tenure <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : tenure_at_covid_z + post_covid: tenure_at_covid_z | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pct_on_phone_tenure <- felm(pct_on_phone ~ post_covid : onsite   + post_covid : onsite : tenure_at_covid_z + post_covid: tenure_at_covid_z | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
complete_call_avg_duration_tenure <- felm(complete_call_avg_duration ~ post_covid : onsite   + post_covid : onsite : tenure_at_covid_z + post_covid: tenure_at_covid_z | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_tenure <- felm(csat_avg ~ post_covid : onsite + post_covid : onsite : tenure_at_covid_z + post_covid:tenure_at_covid_z |   id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_tenure <- felm(not_ready_per_call ~ post_covid : onsite + post_covid : onsite : tenure_at_covid_z + post_covid:tenure_at_covid_z |   id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                           filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_tenure <- felm(pct_2day_call_back ~ post_covid : onsite + post_covid : onsite : tenure_at_covid_z + post_covid:tenure_at_covid_z |   id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_tenure <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : tenure_at_covid_z + post_covid: tenure_at_covid_z | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_per_working_hr_N_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_at_covid_z), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_mu_pre_onsite <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

pct_on_phone_N_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()

complete_call_avg_duration_N_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_mu_pre_onsite <- full_df %>% filter(!is.na(complete_call_avg_duration), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), !is.na(tenure), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(tenure), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(tenure),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(tenure),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(tenure), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(tenure),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()


stargazer(call_tenure,
          pct_on_phone_tenure,
          complete_call_avg_duration_tenure,
          not_ready_tenure, 
          drr2_tenure, 
          csat_avg_tenure,
          call_success_tenure,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          column.labels = c("", "Decomposition", "Call Quality"),
          column.separate = c(1, 2, 3, 1),
          dep.var.labels = c("Calls/Hour", "\\% On Phone","Min./Call",
                             "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          keep = paste0("^",c("post_covid:onsite", "post_covid:onsite:tenure_at_covid_z"), "$"),
          covariate.labels = c("Initially On-Site x Post", "Tenure (Z-Score) x Initially On-Site x Post"),
          add.lines = list(c("Pre Mean On-Site", sprintf("%2.1f",
                                                         c(calls_per_working_hr_mu_pre_onsite,
                                                           pct_on_phone_mu_pre_onsite,
                                                           complete_call_avg_duration_mu_pre_onsite,
                                                           not_ready_per_call_mu_pre_onsite,
                                                           drr2_avg_mu_pre_onsite,csat_avg_mu_pre_onsite,
                                                           call_success_mu_pre_onsite))),
                           c("", "", "", ""),
                           c("\\underline{Percentage Effects}", "", "", ""),
                           c("Initially On-Site x Post", 
                             paste0("",round(100*coef(call_tenure)["post_covid:onsite"]/calls_per_working_hr_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(pct_on_phone_tenure)["post_covid:onsite"]/pct_on_phone_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(complete_call_avg_duration_tenure)["post_covid:onsite"]/complete_call_avg_duration_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_tenure)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_tenure)["post_covid:onsite"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_tenure)["post_covid:onsite"]/csat_avg_mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(call_success_tenure)["post_covid:onsite"]/call_success_mu_pre_onsite, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_tenure))["post_covid:onsite",2]/calls_per_working_hr_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone_tenure))["post_covid:onsite",2]/pct_on_phone_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration_tenure))["post_covid:onsite",2]/complete_call_avg_duration_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_tenure))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_tenure))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_tenure))["post_covid:onsite",2]/csat_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_tenure))["post_covid:onsite",2]/call_success_mu_pre_onsite, 1))),
                           c("", "", "", ""),
                           c("Tenure (Z) x Initially On-Site x Post", 
                             paste0("",round(100*coef(call_tenure)["post_covid:onsite:tenure_at_covid_z"]/calls_per_working_hr_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(pct_on_phone_tenure)["post_covid:onsite:tenure_at_covid_z"]/pct_on_phone_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(complete_call_avg_duration_tenure)["post_covid:onsite:tenure_at_covid_z"]/complete_call_avg_duration_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_tenure)["post_covid:onsite:tenure_at_covid_z"]/not_ready_per_call_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_tenure)["post_covid:onsite:tenure_at_covid_z"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_tenure)["post_covid:onsite:tenure_at_covid_z"]/csat_avg_mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(call_success_tenure)["post_covid:onsite:tenure_at_covid_z"]/call_success_mu_pre_onsite, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_tenure))["post_covid:onsite:tenure_at_covid_z",2]/calls_per_working_hr_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone_tenure))["post_covid:onsite:tenure_at_covid_z",2]/pct_on_phone_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration_tenure))["post_covid:onsite:tenure_at_covid_z",2]/complete_call_avg_duration_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_tenure))["post_covid:onsite:tenure_at_covid_z",2]/not_ready_per_call_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_tenure))["post_covid:onsite:tenure_at_covid_z",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_tenure))["post_covid:onsite:tenure_at_covid_z",2]/csat_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_tenure))["post_covid:onsite:tenure_at_covid_z",2]/call_success_mu_pre_onsite, 1))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Preferred Controls", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_per_working_hr_N_workers,
                                      pct_on_phone_N_workers,
                                      complete_call_avg_duration_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers,
                                      call_success_N_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(call_tenure$N, big.mark = ","),
                             format(pct_on_phone_tenure$N, big.mark = ","),
                             format(pct_on_phone_tenure$N, big.mark = ","),
                             format(not_ready_tenure$N, big.mark = ","),
                             format(drr2_tenure$N, big.mark = ","),
                             format(csat_avg_tenure$N, big.mark = ","),
                             format(call_success_tenure$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_tenure_continuous.tex"))

file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_tenure_continuous.tex"))
write_file(str_replace(file, "..Calls/Hour......On Phone...Min..Call...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "\\\\cline{3-4} \\\\cline{5-7} \\\\\\\\[-1.8ex] 
                       & \\\\underline{Calls} & \\\\% On & \\\\underline{Min.}  & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Hour & Phone & Call  & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_did_donut_aux_measures_tenure_continuous.tex"))



#### .------------------------------------------------------------------- ######
### Table A.12 Parental Table ####
call_kids <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : child_caregiver | paste(post_covid, child_caregiver) + id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                    filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_parent <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : d_mother + post_covid : onsite : d_father | paste(post_covid, d_mother) + paste(post_covid, d_father) +id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_kids <- felm(csat_avg ~ post_covid : onsite + post_covid : onsite : child_caregiver  | paste(child_caregiver, post_covid) + id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                        filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_parent <- felm(csat_avg ~ post_covid : onsite + post_covid : onsite : d_mother + post_covid : onsite : d_father  | paste(d_father, post_covid) + paste(d_mother, post_covid) + id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_kids <- felm(not_ready_per_call ~ post_covid : onsite  + post_covid : onsite : child_caregiver |  paste(child_caregiver, post_covid) +id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                         filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_parent <- felm(not_ready_per_call ~ post_covid : onsite  + post_covid : onsite : d_mother + post_covid : onsite : d_father | paste(post_covid, d_father) +paste(post_covid, d_mother) +id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                           filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_kids <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : child_caregiver | id_employee +  paste(post_covid,child_caregiver)  + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                    filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_parent <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : d_mother + post_covid : onsite : d_father | id_employee +  paste(post_covid, d_mother) +paste(post_covid, d_father) +paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

call_success_kids <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : child_caregiver | paste(post_covid, child_caregiver) + id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_parent <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : d_mother + post_covid : onsite : d_father | paste(post_covid, d_mother) + paste(post_covid, d_father) +id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

full_df <- full_df %>% mutate(no_kids = 1-child_caregiver, kids = child_caregiver)
call_kids_rev <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : no_kids | id_employee + paste(post_covid,kids) +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                        filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_kids_rev <- felm(csat_avg ~ post_covid : onsite  + post_covid : onsite : no_kids | id_employee + paste(post_covid,kids) +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_kids_rev <- felm(not_ready_per_call ~ post_covid : onsite + post_covid : onsite : no_kids  | id_employee + paste(post_covid,kids) +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_kids_rev <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : no_kids | id_employee + paste(post_covid,kids) +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                        filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_kids_rev <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : no_kids | id_employee + paste(post_covid,kids) +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_per_working_hr_N_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_onsite_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_remote_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_mu_pre_onsite <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), !is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(child_caregiver), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(child_caregiver), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(child_caregiver),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()

calls_per_working_hr_mu_pre_onsite_kids <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(kids), kids==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
calls_per_working_hr_mu_pre_onsite_no_kids <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(kids), kids==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
csat_avg_mu_pre_onsite_kids <- full_df %>% filter(!is.na(csat_avg), !is.na(kids), kids==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()
csat_avg_mu_pre_onsite_no_kids <- full_df %>% filter(!is.na(csat_avg), !is.na(kids), kids==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()
not_ready_per_call_mu_pre_onsite_kids <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(kids), kids==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()
not_ready_per_call_mu_pre_onsite_no_kids <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(kids), kids==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()
drr2_avg_mu_pre_onsite_kids <- full_df %>% filter(!is.na(kids),!is.na(drr2_avg), kids==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()
drr2_avg_mu_pre_onsite_no_kids <- full_df %>% filter(!is.na(kids),!is.na(drr2_avg), kids==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()
call_success_mu_pre_onsite_kids <- full_df %>% filter(!is.na(kids),!is.na(drr2_success_per_hour), kids==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()
call_success_mu_pre_onsite_no_kids <- full_df %>% filter(!is.na(kids),!is.na(drr2_success_per_hour), kids==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(call_kids,
          not_ready_kids, 
          drr2_kids, 
          csat_avg_kids,
          call_success_kids,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Hour", "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially On-Site x Post", "Parent x Initially On-Site x Post"),
          add.lines = list(c("Pre Mean On-Site, Parent", sprintf("%2.1f",
                                                                 c(calls_per_working_hr_mu_pre_onsite_kids,
                                                                   not_ready_per_call_mu_pre_onsite_kids,
                                                                   drr2_avg_mu_pre_onsite_kids,csat_avg_mu_pre_onsite_kids,
                                                                   call_success_mu_pre_onsite_kids))),
                           c("Pre Mean On-Site, Non-Parent", sprintf("%2.1f",
                                                                     c(calls_per_working_hr_mu_pre_onsite_no_kids,
                                                                       not_ready_per_call_mu_pre_onsite_no_kids,
                                                                       drr2_avg_mu_pre_onsite_no_kids,csat_avg_mu_pre_onsite_no_kids,
                                                                       call_success_mu_pre_onsite_no_kids))),
                           c("", "", "", ""),
                           c("\\underline{Percentage Effects}", "", "", ""),
                           c("\\textbf{Parent:} Initially On-Site x Post", 
                             paste0("",round(100*coef(call_kids)["post_covid:onsite"]/calls_per_working_hr_mu_pre_onsite_kids, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_kids)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite_kids, 1), "\\%"),
                             paste0("",round(100*coef(drr2_kids)["post_covid:onsite"]/drr2_avg_mu_pre_onsite_kids, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_kids)["post_covid:onsite"]/csat_avg_mu_pre_onsite_kids, 2), "\\%"),
                             paste0("",round(100*coef(call_success_kids)["post_covid:onsite"]/call_success_mu_pre_onsite_kids, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_kids))["post_covid:onsite",2]/calls_per_working_hr_mu_pre_onsite_kids, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_kids))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite_kids, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_kids))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite_kids, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_kids))["post_covid:onsite",2]/csat_avg_mu_pre_onsite_kids, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_kids))["post_covid:onsite",2]/call_success_mu_pre_onsite_kids, 1))),
                           c("", "", "", ""),
                           c("\\textbf{Non-Parent:} Initially On-Site x Post", 
                             paste0("",round(100*coef(call_kids_rev)["post_covid:onsite"]/calls_per_working_hr_mu_pre_onsite_no_kids, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_kids_rev)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite_no_kids, 1), "\\%"),
                             paste0("",round(100*coef(drr2_kids_rev)["post_covid:onsite"]/drr2_avg_mu_pre_onsite_no_kids, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_kids_rev)["post_covid:onsite"]/csat_avg_mu_pre_onsite_no_kids, 2), "\\%"),
                             paste0("",round(100*coef(call_success_kids_rev)["post_covid:onsite"]/call_success_mu_pre_onsite_no_kids, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_kids_rev))["post_covid:onsite",2]/calls_per_working_hr_mu_pre_onsite_no_kids, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_kids_rev))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite_no_kids, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_kids_rev))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite_no_kids, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_kids_rev))["post_covid:onsite",2]/csat_avg_mu_pre_onsite_no_kids, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_kids_rev))["post_covid:onsite",2]/call_success_mu_pre_onsite_no_kids, 1))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Parent x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Worker FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Age x Gender x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Call Queue FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_per_working_hr_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers,
                                      call_success_N_workers), big.mark = ",")),
                           c("\\# Initially On-site", 
                             format(c(calls_per_working_hr_N_onsite_workers,
                                      not_ready_per_call_N_onsite_workers,
                                      drr2_avg_N_onsite_workers,
                                      csat_avg_N_onsite_workers,
                                      call_success_N_onsite_workers), big.mark = ",")),
                           c("\\# Already Remote",format(c(calls_per_working_hr_N_remote_workers,
                                                           not_ready_per_call_N_remote_workers,
                                                           drr2_avg_N_remote_workers,
                                                           csat_avg_N_remote_workers,
                                                           call_success_N_remote_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(call_kids$N, big.mark = ","),
                             format(not_ready_kids$N, big.mark = ","),
                             format(drr2_kids$N, big.mark = ","),
                             format(csat_avg_kids$N, big.mark = ","),
                             format(call_success_kids$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_parent.tex"))

file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_parent.tex"))
write_file(str_replace(file, "..Calls/Hour...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "& \\\\underline{Calls} & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Hour   & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_did_donut_aux_measures_parent.tex"))

#### .------------------------------------------------------------------- ######
### Table A.13 Workspace Table ####
call_workspace <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : no_dedicated_workspace  | id_employee +  paste(post_covid, no_dedicated_workspace) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                         filter(!is.na(wfh_room), post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_workspace <- felm(csat_avg ~ post_covid : onsite   + post_covid : onsite : no_dedicated_workspace  | id_employee +  paste(post_covid, no_dedicated_workspace) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(!is.na(wfh_room), post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_workspace <- felm(not_ready_per_call ~ post_covid : onsite   + post_covid : onsite : no_dedicated_workspace  | id_employee +  paste(post_covid, no_dedicated_workspace) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(!is.na(wfh_room), post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_workspace <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : no_dedicated_workspace  | id_employee +  paste(post_covid, no_dedicated_workspace) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                         filter(!is.na(wfh_room), post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_workspace <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : no_dedicated_workspace  | id_employee +  paste(post_covid, no_dedicated_workspace) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                 filter(!is.na(wfh_room), post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_per_working_hr_N_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_onsite_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_remote_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_mu_pre_onsite <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), !is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(no_dedicated_workspace), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(no_dedicated_workspace), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(no_dedicated_workspace),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()


stargazer(call_workspace,
          not_ready_workspace, 
          drr2_workspace, 
          csat_avg_workspace,
          call_success_workspace,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Hour", "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially On-Site x Post", "No Private Workspace x Initially On-Site x Post"),
          add.lines = list(c("Pre Mean On-Site", sprintf("%2.1f",
                                                         c(calls_per_working_hr_mu_pre_onsite,
                                                           not_ready_per_call_mu_pre_onsite,
                                                           drr2_avg_mu_pre_onsite,csat_avg_mu_pre_onsite,
                                                           call_success_mu_pre_onsite))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Worker FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Age x Gender x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Call Queue FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_per_working_hr_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers,
                                      call_success_N_workers), big.mark = ",")),
                           c("\\# Initially On-site", 
                             format(c(calls_per_working_hr_N_onsite_workers,
                                      not_ready_per_call_N_onsite_workers,
                                      drr2_avg_N_onsite_workers,
                                      csat_avg_N_onsite_workers,
                                      call_success_N_onsite_workers), big.mark = ",")),
                           c("\\# Already Remote",format(c(calls_per_working_hr_N_remote_workers,
                                                           not_ready_per_call_N_remote_workers,
                                                           drr2_avg_N_remote_workers,
                                                           csat_avg_N_remote_workers,
                                                           call_success_N_remote_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(call_workspace$N, big.mark = ","),
                             format(not_ready_workspace$N, big.mark = ","),
                             format(drr2_workspace$N, big.mark = ","),
                             format(csat_avg_workspace$N, big.mark = ","),
                             format(call_success_workspace$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_workspace.tex"))



file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_workspace.tex"))
write_file(str_replace(file, "..Calls/Hour...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "& \\\\underline{Calls} & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Hour   & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_did_donut_aux_measures_workspace.tex"))


#### .------------------------------------------------------------------- ######
### Table A.14 Gender Table ####
call_female <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : b_male | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_female <- felm(csat_avg ~ post_covid : onsite  + post_covid : onsite : b_male | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_female <- felm(not_ready_per_call ~ post_covid : onsite + post_covid : onsite : b_male  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                           filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_female <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : b_male | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_female <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : b_male | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

call_female_rev <- felm(calls_per_working_hr ~ post_covid : onsite   + post_covid : onsite : female | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
csat_avg_female_rev <- felm(csat_avg ~ post_covid : onsite  + post_covid : onsite : female | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_female_rev <- felm(not_ready_per_call ~ post_covid : onsite + post_covid : onsite : female  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                               filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_female_rev <- felm(pct_2day_call_back ~ post_covid : onsite   + post_covid : onsite : female | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_female_rev <- felm(drr2_success_per_hour ~ post_covid : onsite   + post_covid : onsite : female | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                  filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_per_working_hr_N_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(female), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_mu_pre_onsite_female <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(female), female==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
calls_per_working_hr_mu_pre_onsite_male <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(female), female==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(female), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite_female <- full_df %>% filter(!is.na(csat_avg), !is.na(female), female==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()
csat_avg_mu_pre_onsite_male <- full_df %>% filter(!is.na(csat_avg), !is.na(female), female==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), !is.na(female), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite_female <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(female), female==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()
not_ready_per_call_mu_pre_onsite_male <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(female), female==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(female),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite_female <- full_df %>% filter(!is.na(female),!is.na(drr2_avg), female==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()
drr2_avg_mu_pre_onsite_male <- full_df %>% filter(!is.na(female),!is.na(drr2_avg), female==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(female), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite_female <- full_df %>% filter(!is.na(female),!is.na(drr2_success_per_hour), female==1,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()
call_success_mu_pre_onsite_male <- full_df %>% filter(!is.na(female),!is.na(drr2_success_per_hour), female==0,post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()


stargazer(call_female,
          not_ready_female, 
          drr2_female, 
          csat_avg_female,
          call_success_female,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Hour", "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially On-Site x Post", "Male x Initially On-Site x Post"),
          add.lines = list(c("Pre Mean On-Site, Female", sprintf("%2.1f",
                                                                 c(calls_per_working_hr_mu_pre_onsite_female,
                                                                   not_ready_per_call_mu_pre_onsite_female,
                                                                   drr2_avg_mu_pre_onsite_female,csat_avg_mu_pre_onsite_female,
                                                                   call_success_mu_pre_onsite_female))),
                           c("Pre Mean On-Site, Male", sprintf("%2.1f",
                                                               c(calls_per_working_hr_mu_pre_onsite_male,
                                                                 not_ready_per_call_mu_pre_onsite_male,
                                                                 drr2_avg_mu_pre_onsite_male,csat_avg_mu_pre_onsite_male,
                                                                 call_success_mu_pre_onsite_male))),
                           c("", "", "", ""),
                           c("\\underline{Percentage Effects}", "", "", ""),
                           c("\\textbf{Female:} Initially On-Site x Post", 
                             paste0("",round(100*coef(call_female)["post_covid:onsite"]/calls_per_working_hr_mu_pre_onsite_female, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_female)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite_female, 1), "\\%"),
                             paste0("",round(100*coef(drr2_female)["post_covid:onsite"]/drr2_avg_mu_pre_onsite_female, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_female)["post_covid:onsite"]/csat_avg_mu_pre_onsite_female, 2), "\\%"),
                             paste0("",round(100*coef(call_success_female)["post_covid:onsite"]/call_success_mu_pre_onsite_female, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_female))["post_covid:onsite",2]/calls_per_working_hr_mu_pre_onsite_female, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_female))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite_female, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_female))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite_female, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_female))["post_covid:onsite",2]/csat_avg_mu_pre_onsite_female, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_female))["post_covid:onsite",2]/call_success_mu_pre_onsite_female, 1))),
                           c("", "", "", ""),
                           c("\\textbf{Male:} Initially On-Site x Post", 
                             paste0("",round(100*coef(call_female_rev)["post_covid:onsite"]/calls_per_working_hr_mu_pre_onsite_male, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_female_rev)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite_male, 1), "\\%"),
                             paste0("",round(100*coef(drr2_female_rev)["post_covid:onsite"]/drr2_avg_mu_pre_onsite_male, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg_female_rev)["post_covid:onsite"]/csat_avg_mu_pre_onsite_male, 2), "\\%"),
                             paste0("",round(100*coef(call_success_female_rev)["post_covid:onsite"]/call_success_mu_pre_onsite_male, 2), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(call_female_rev))["post_covid:onsite",2]/calls_per_working_hr_mu_pre_onsite_male, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_female_rev))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite_male, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_female_rev))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite_male, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg_female_rev))["post_covid:onsite",2]/csat_avg_mu_pre_onsite_male, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success_female_rev))["post_covid:onsite",2]/call_success_mu_pre_onsite_male, 1))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Worker FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Age x Gender x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Call Queue FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_per_working_hr_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers,
                                      call_success_N_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(call_female$N, big.mark = ","),
                             format(not_ready_female$N, big.mark = ","),
                             format(drr2_female$N, big.mark = ","),
                             format(csat_avg_female$N, big.mark = ","),
                             format(call_success_female$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_female.tex"))

file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_female.tex"))
write_file(str_replace(file, "..Calls/Hour...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "& \\\\underline{Calls} & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Hour   & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_did_donut_aux_measures_female.tex"))


#### .------------------------------------------------------------------- ######
### Table A.15 Remote Work and Investments in Workers ####
training1 <- felm(sch_training_min ~ post_covid : onsite + onsite + post_covid |  0 | 0 | id_employee, data =full_df %>%
                    mutate(sch_training_min = 30*sch_training_min) %>%
                    filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
training2 <- felm(sch_training_min ~ post_covid : onsite + onsite + post_covid + poly(days_in_co, 4) |  0 | 0 | id_employee, data =full_df %>%
                    mutate(sch_training_min = 30*sch_training_min) %>%
                    filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
training3 <- felm(sch_training_min ~ post_covid : onsite + onsite  + poly(days_in_co, 4) |  paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                    mutate(sch_training_min = 30*sch_training_min) %>%
                    filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
training4 <- felm(sch_training_min ~ post_covid : onsite + onsite  |  paste(dt, dt_hired_month) +paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                    mutate(sch_training_min = 30*sch_training_min) %>%
                    filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
training5 <- felm(sch_training_min ~ post_covid : onsite + onsite |  paste(post_covid, female, age) + paste(dt, dt_hired_month) +paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                    mutate(sch_training_min = 30*sch_training_min) %>%
                    filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))


mu_pre_training <- full_df %>%
  mutate(sch_training_min = 30*sch_training_min) %>%
  filter(onsite==1, dt < as.Date("2020-03-15")) %>%
  pull(sch_training_min) %>% mean(na.rm=T)

stargazer(training1, training2, training3, training4,training5,
          digits = 2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = "Avg. New Skill Training Min. Per Month",
          covariate.labels = c("Initially On-Site x Post",
                               "Initially On-Site", "Post"),
          keep = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          order = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines =  list(c("R2", 
                              sprintf("%2.3f", summary(training1)$r2),
                              sprintf("%2.3f", summary(training2)$r2),
                              sprintf("%2.2f", summary(training3)$r2),
                              sprintf("%2.2f", summary(training4)$r2),
                              sprintf("%2.2f", summary(training5)$r2)),
                            c("Pre Mean On-Site", sprintf("%2.1f",
                                                          c(mu_pre_training,
                                                            mu_pre_training,
                                                            mu_pre_training,
                                                            mu_pre_training,
                                                            mu_pre_training,
                                                            mu_pre_training,
                                                            mu_pre_training))),
                            c("", " ", " ", " ", " ", " ", " "),
                            c("\\underline{Percentage Effect}", " ", " ", " ", " ", " ", " "),
                            c("Initially On-Site x Post", 
                              paste0("",round(100*coef(training1)["post_covid:onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training2)["post_covid:onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training3)["post_covid:onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training4)["post_covid:onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training5)["post_covid:onsite"]/mu_pre_training, 1), "\\%")),
                            c("Initially On-Site", 
                              paste0("",round(100*coef(training1)["onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training2)["onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training3)["onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training4)["onsite"]/mu_pre_training, 1), "\\%"),
                              paste0("",round(100*coef(training5)["onsite"]/mu_pre_training, 1), "\\%"))),
          table.layout ="-#-t-a-",
          float = F,
          out = file.path(output.path, "training_table_stacked.tex"))




one_on_one1 <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite + post_covid |  0 | 0 | id_employee, data =full_df %>%
                      mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                      filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(one_on_one1)
one_on_one2 <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite + post_covid + poly(days_in_co, 4) |  0 | 0 | id_employee, data =full_df %>%
                      mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                      filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(one_on_one2)
one_on_one3 <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite + poly(days_in_co, 4) |  paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                      mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                      filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(one_on_one3)
one_on_one4 <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite |  paste(dt, dt_hired_month) +paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                      mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                      filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(one_on_one4)
one_on_one5 <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite |  paste(post_covid, female, age) + paste(dt, dt_hired_month) +paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                      mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                      filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(one_on_one5)

mu_pre_one_on_one <- full_df %>%
  mutate(sch_90_meeting_n = 60*30*(sch_90_meeting_n>0)) %>%
  filter(onsite==1, dt < as.Date("2020-03-15")) %>%
  pull(sch_90_meeting_n) %>% mean(na.rm=T)
N_onsite <- full_df %>%
  filter(onsite==1, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()
N_remote <- full_df %>%
  filter(onsite==0, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()
N_workers <- full_df %>%
  filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()

stargazer(one_on_one1, one_on_one2, one_on_one3, one_on_one4,one_on_one5,
          digits = 2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = "Avg. Manager One-on-One Min. Per Month",
          covariate.labels = c("Initially On-Site x Post",
                               "Initially On-Site", "Post"),
          keep = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          order = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines =  list(c("R2", 
                              sprintf("%2.3f", summary(one_on_one1)$r2),
                              sprintf("%2.3f", summary(one_on_one2)$r2),
                              sprintf("%2.2f", summary(one_on_one3)$r2),
                              sprintf("%2.2f", summary(one_on_one4)$r2),
                              sprintf("%2.2f", summary(one_on_one5)$r2)),
                            c("Pre Mean On-Site", sprintf("%2.1f",
                                                          c(mu_pre_one_on_one,
                                                            mu_pre_one_on_one,
                                                            mu_pre_one_on_one,
                                                            mu_pre_one_on_one,
                                                            mu_pre_one_on_one,
                                                            mu_pre_one_on_one,
                                                            mu_pre_one_on_one))),
                            c("", " ", " ", " ", " ", " ", " "),
                            c("\\underline{Percentage Effect}", " ", " ", " ", " ", " ", " "),
                            c("Initially On-Site x Post", 
                              paste0("",round(100*coef(one_on_one1)["post_covid:onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one2)["post_covid:onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one3)["post_covid:onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one4)["post_covid:onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one5)["post_covid:onsite"]/mu_pre_one_on_one, 1), "\\%")),
                            c("Initially On-Site", 
                              paste0("",round(100*coef(one_on_one1)["onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one2)["onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one3)["onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one4)["onsite"]/mu_pre_one_on_one, 1), "\\%"),
                              paste0("",round(100*coef(one_on_one5)["onsite"]/mu_pre_one_on_one, 1), "\\%")),
                            c("", "", "", "", ""),
                            c("Quartic in Worker Tenure", "", "\\checkmark", "\\checkmark", "", "", "", ""),
                            c("Date x Hire Month FE", "", "", "", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("Call-Queue FE", "", "",  "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("Age by Gender by Post FE", "", "", "","", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("", "", "", "", ""),
                            c("\\# Workers", 
                              format(c(N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers), big.mark = ","))),
          table.layout ="-t-a-",
          float = F,
          out = file.path(output.path, "manager_one_on_one_table_stacked.tex"))


#### .------------------------------------------------------------------- ######
### Table A.16 Remote Work and Promotions ####
headcount_samp <- headcount %>%
  # limit to workers who were ever in our main sample
  filter(id_employee %in% c(full_df$id_employee)) %>%
  # limit to workers who are either on-site or hired to be remote
  filter(start_remote=="Start Remote" | loc_remote==F) %>% 
  # limit to the 6-month bandwidth around the office closures
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30)) %>%
  # limit to workers who are either just promoted or not yet promoted
  filter(csr_level %in% c("Associate", "Standard") | promoted_to_advanced>0)


promo1 <- felm(promoted_to_advanced ~ post_covid + post_covid : onsite + onsite   | 0 | 0 | id_employee, data =headcount_samp %>%
                 mutate(days_in_co = as.numeric(dt - dt_hired),
                        promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                 filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
promo2 <- felm(promoted_to_advanced ~ post_covid + post_covid : onsite + onsite + poly(days_in_co, 4)   | 0 | 0 | id_employee, data =headcount_samp %>%
                 mutate(days_in_co = as.numeric(dt - dt_hired),
                        promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                 filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
promo3 <- felm(promoted_to_advanced ~ post_covid : onsite + onsite + poly(days_in_co, 4) |  paste(dt, lag_call_type, time_zone) | 0 | id_employee, data =headcount_samp %>%
                 mutate(promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                 filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
promo4 <- felm(promoted_to_advanced ~ post_covid : onsite + onsite  |  paste(dt_hired_month, dt) + paste(dt, lag_call_type, time_zone) | 0 | id_employee, data =headcount_samp %>%
                 mutate(promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                 filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
promo5 <- felm(promoted_to_advanced ~ post_covid : onsite + onsite  | paste(post_covid,female,age)+  paste(dt_hired_month, dt) + paste(dt, lag_call_type, time_zone) | 0 | id_employee, data =headcount_samp %>%
                 mutate(promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                 filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))

mu_pre_promo <- headcount_samp %>%
  mutate(days_in_co = as.numeric(dt - dt_hired),
         promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
  filter(onsite==1, dt < as.Date("2020-03-15")) %>%
  pull(promoted_to_advanced) %>% mean(na.rm=T)
N_onsite <- headcount_samp %>%
  mutate(days_in_co = as.numeric(dt - dt_hired),
         promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
  filter(onsite==1, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()
N_remote <- headcount_samp %>%
  mutate(days_in_co = as.numeric(dt - dt_hired),
         promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
  filter(onsite==0, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()
N_workers <- headcount_samp %>%
  mutate(days_in_co = as.numeric(dt - dt_hired),
         promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
  filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")) %>%
  pull(id_employee) %>% n_distinct()


stargazer(promo1, promo2, promo3, promo4,promo5,
          digits = 2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = "\\% Promoted Each Month",
          covariate.labels = c("Initially On-Site x Post",
                               "Initially On-Site", "Post"),
          keep = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          order = paste0("^",c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines =  list(c("Pre Mean On-Site", sprintf("%2.1f",
                                                          c(mu_pre_promo,
                                                            mu_pre_promo,
                                                            mu_pre_promo,
                                                            mu_pre_promo,
                                                            mu_pre_promo,
                                                            mu_pre_promo,
                                                            mu_pre_promo))),
                            c("", " ", " ", " ", " ", " ", " "),
                            c("\\underline{Percentage Effect}", " ", " ", " ", " ", " ", " "),
                            c("Initially On-Site x Post", 
                              paste0("",round(100*coef(promo1)["post_covid:onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo2)["post_covid:onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo3)["post_covid:onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo4)["post_covid:onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo5)["post_covid:onsite"]/mu_pre_promo, 1), "\\%")),
                            c("", 
                              sprintf("(%2.1f)",round(100*coef(summary(promo1))["post_covid:onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo2))["post_covid:onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo3))["post_covid:onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo4))["post_covid:onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo5))["post_covid:onsite",2]/mu_pre_promo, 1))),
                            c("Initially On-Site", 
                              paste0("",round(100*coef(promo1)["onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo2)["onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo3)["onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo4)["onsite"]/mu_pre_promo, 1), "\\%"),
                              paste0("",round(100*coef(promo5)["onsite"]/mu_pre_promo, 1), "\\%")),
                            c("", 
                              sprintf("(%2.1f)",round(100*coef(summary(promo1))["onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo2))["onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo3))["onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo4))["onsite",2]/mu_pre_promo, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(promo5))["onsite",2]/mu_pre_promo, 1))),
                            c("", "", "", "", ""),
                            c("Quartic in Worker Tenure", "", "\\checkmark", "\\checkmark", "", "", "", ""),
                            c("Date x Hire Month FE", "", "", "", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("Call-Queue FE", "", "",  "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("Age by Gender by Post FE", "", "", "","", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c(" ", " ", " ", " ", " ", " ", " "),
                            c("\\# Workers", 
                              format(c(N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers,
                                       N_workers), big.mark = ",")),
                            c("\\# Initially On-Site", 
                              format(c(N_onsite,
                                       N_onsite,
                                       N_onsite,
                                       N_onsite,
                                       N_onsite,
                                       N_onsite,
                                       N_onsite), big.mark = ",")),
                            c("\\# Initially Remote",format(c(N_remote,
                                                              N_remote,
                                                              N_remote,
                                                              N_remote,
                                                              N_remote,
                                                              N_remote,
                                                              N_remote), big.mark = ",")),
                            c("\\# Worker Days", 
                              format(sum(promo1$N), big.mark = ","),
                              format(sum(promo2$N), big.mark = ","),
                              format(sum(promo3$N), big.mark = ","),
                              format(sum(promo4$N), big.mark = ","),
                              format(sum(promo5$N), big.mark = ","))),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "manager_promo_table.tex"))



#### .------------------------------------------------------------------- ######
### Table A.17 Selection $14/hour locations ####
df_selection_covid_14 <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"),
         entry_pay_at_location==14)

mu_14 <- mean(df_selection_covid_14 %>% pull(calls_per_working_hr))
std_14 <- sqrt(var(df_selection_covid_14 %>% pull(calls_per_working_hr)))
N_14_workers <- n_distinct(df_selection_covid_14 %>% pull(id_employee))
N_14_days <- nrow(df_selection_covid_14)
N_14_remote_workers <- n_distinct(df_selection_covid_14 %>% filter(loc_remote==T) %>% pull(id_employee))
N_14_onsite_workers <- n_distinct(df_selection_covid_14 %>% filter(loc_remote==F) %>% pull(id_employee))


raw <- felm(calls_per_working_hr ~ remote | 0 | 0 | id_employee, data = df_selection_covid_14)
dem <- felm(calls_per_working_hr ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid_14)
queue <- felm(calls_per_working_hr ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid_14)
queue_covid <- felm(calls_per_working_hr ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid_14)
queue_pay_oo <- felm(calls_per_working_hr ~ remote  +  covid_cases_per_10k  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid_14%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(calls_per_working_hr ~ remote + covid_cases_per_10k  + d_mother + d_father    + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid_14)


N_workers <- df_selection_covid_14 %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid_14 %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid_14 %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid_14 %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid_14 %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid_14 %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid_14 %>% filter(onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_onsite_ch <- df_selection_covid_14 %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay_oo,
          queue_caregiver,
          digits = 2,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Remote Hire", 
                               "County Covid Cases/10K",
                               "Local Outside Option Pay in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Dependent Mean On-Site Hire", sprintf("%2.2f",
                                                                    c(mu_onsite,
                                                                      mu_onsite,
                                                                      mu_onsite,
                                                                      mu_onsite,
                                                                      mu_onsite,
                                                                      mu_onsite,
                                                                      mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote Hire in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 5),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 5),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 5),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_14hr.tex"))


#### .------------------------------------------------------------------- ######
### Table A.18 Selection Schedule Controls ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"))
pref <- felm(calls_per_working_hr ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_call_min <- felm(calls_per_working_hr ~ remote  | round(sch_call_work_min) + paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_call_email <- felm(calls_per_working_hr ~ remote  | round(sch_call_work_min) + round(sch_email_min) +paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_call_email_meeting <- felm(calls_per_working_hr ~ remote  | round(sch_team_huddle_min) + round(sch_call_work_min) + round(sch_email_min) +paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_call_email_meeting_other <- felm(calls_per_working_hr ~ remote  | round(sch_other) +round(sch_team_huddle_min) + round(sch_call_work_min) + round(sch_email_min) +paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid %>%
                                             mutate(sch_other = sch_tot_scheduled_min - sch_team_huddle_min - sch_call_min - sch_email_min))
N_workers <- df_selection_covid %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid %>% filter(onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_onsite_ch <- df_selection_covid %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(pref,
          pref_plus_call_min,
          pref_plus_call_email,
          pref_plus_call_email_meeting,
          pref_plus_call_email_meeting_other,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Initially Remote"),
          keep =  paste0("^", c("remote"),"$"),
          order = paste0("^", c("remote"), "$"),
          add.lines = list(c("Initially Remote in \\%", 
                             paste0("",round(100*coef(pref)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_call_min)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_call_email)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_call_email_meeting)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_call_email_meeting_other)["remote"]/mu_onsite, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(pref))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_call_min))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_call_email))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_call_email_meeting))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_call_email_meeting_other))["remote",2]/mu_onsite, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Preferred", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Call Min. FE", "","$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Email Min. FE", "","",  "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Meeting Min. FE", "","", "", "",  "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Other Min. FE", "","", "", "","",  "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6)),
                           c("\\# Worker Days", 
                             format(pref$N, big.mark = ","),
                             format(pref_plus_call_min$N, big.mark = ","),
                             format(pref_plus_call_email$N, big.mark = ","),
                             format(pref_plus_call_email_meeting$N, big.mark = ","),
                             format(pref_plus_call_email_meeting_other$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_schedule.tex"))

#### .------------------------------------------------------------------- ######
### Table A.19 Selection Geographic Controls ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"))
pref <- felm(calls_per_working_hr ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_covid <- felm(calls_per_working_hr ~ remote + covid_cases_per_10k + covid_deaths_per_100k | paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
pref_plus_loc_q <- felm(calls_per_working_hr ~ remote + covid_cases_per_10k + covid_deaths_per_100k + msa_csr_pct_jobs | paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid %>%
                          mutate(msa_csr_pct_jobs = ifelse(is.na(msa_csr_pct_jobs), state_csr_pct_jobs, msa_csr_pct_jobs)))
pref_plus_unemp <- felm(calls_per_working_hr ~ remote + covid_cases_per_10k + covid_deaths_per_100k + msa_csr_pct_jobs + msa_unemployment_rate |paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid %>%
                          mutate(msa_csr_pct_jobs = ifelse(is.na(msa_csr_pct_jobs), state_csr_pct_jobs, msa_csr_pct_jobs)) %>%
                          mutate(sch_other = sch_tot_scheduled_min - sch_team_huddle_min - sch_call_min - sch_email_min))
N_workers <- n_distinct(df_selection_covid$id_employee)
stargazer(pref,
          pref_plus_covid,
          pref_plus_loc_q,
          pref_plus_unemp,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls per Hour"),
          covariate.labels = c("Remote Hire",
                               "Covid-19 Cases/10K",
                               "Covid-19 Deaths/100K",
                               "\\% In Customer Service",
                               "\\% Unemployed"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "msa_csr_pct_jobs",
                                "msa_unemployment_rate"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "covid_deaths_per_100k",
                                "msa_csr_pct_jobs",
                                "msa_unemployment_rate"), "$"),
          add.lines = list(c("Remote Hire in \\%", 
                             paste0("",round(100*coef(pref)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_covid)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_loc_q)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(pref_plus_unemp)["remote"]/mu_onsite, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(pref))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_covid))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_loc_q))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(pref_plus_unemp))["remote",2]/mu_onsite, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Preferred", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6)),
                           c("\\# Worker Days", 
                             format(pref$N, big.mark = ","),
                             format(pref_plus_call_min$N, big.mark = ","),
                             format(pref_plus_call_email$N, big.mark = ","),
                             format(pref_plus_call_email_meeting$N, big.mark = ","),
                             format(pref_plus_call_email_meeting_other$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          digits=2,
          out = file.path(output.path, "covid_selection_msa_controls.tex"))

#### .------------------------------------------------------------------- ######
### Table A.20 Selection CSAT Table ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"))
raw <- felm(csat_avg ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(csat_avg ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(csat_avg ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(csat_avg ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(csat_avg ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(csat_avg ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(csat_avg ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)


N_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>% filter(!is.na(csat_avg)) %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>% filter(!is.na(csat_avg)) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid%>% filter(!is.na(csat_avg))  %>% filter(onsite==1) %>% pull(csat_avg) %>% mean()
mu_onsite_ch <- df_selection_covid%>% filter(!is.na(csat_avg))  %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(csat_avg) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay,
          queue_pay_oo,
          queue_caregiver,
          type = "latex",
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Satisfaction Rating (out of 5)"),
          covariate.labels = c("Remote Hire", 
                               "County Covid Cases/10K",
                               "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Dependent Mean Initially On-Site", sprintf("%2.2f",
                                                                         c(mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote Hire in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 6),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 6),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_csat.tex"))

#### .------------------------------------------------------------------- ######
### Table A.21 Selection Hold Time Table ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"))
raw <- felm(not_ready_per_call ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(not_ready_per_call ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(not_ready_per_call ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(not_ready_per_call ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(not_ready_per_call ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(not_ready_per_call ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(not_ready_per_call ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

N_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid%>% filter(!is.na(not_ready_per_call))  %>% filter(onsite==1) %>% pull(not_ready_per_call) %>% mean()
mu_onsite_ch <- df_selection_covid%>% filter(!is.na(not_ready_per_call))  %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(not_ready_per_call) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay,
          queue_pay_oo,
          queue_caregiver,
          type = "latex",
          digits =2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Hold Min./Call"),
          covariate.labels = c("Remote Hire", 
                               "County Covid Cases/10K",
                               "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Dependent Mean Initially On-Site", sprintf("%2.2f",
                                                                         c(mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote Hire in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 6),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 6),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_hold_time.tex"))


#### .------------------------------------------------------------------- ######
### Table A.22 Selection Callback Table ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06"))

raw <- felm(pct_2day_call_back ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(pct_2day_call_back ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(pct_2day_call_back ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(pct_2day_call_back ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(pct_2day_call_back ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(pct_2day_call_back ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(pct_2day_call_back ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

N_workers <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>% filter(!is.na(pct_2day_call_back)) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid%>% filter(!is.na(pct_2day_call_back))  %>% filter(onsite==1) %>% pull(pct_2day_call_back) %>% mean()
mu_onsite_ch <- df_selection_covid%>% filter(!is.na(pct_2day_call_back))  %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(pct_2day_call_back) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay,
          queue_pay_oo,
          queue_caregiver,
          type = "latex",
          digits =2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Percent who Call Back in Two Days"),
          covariate.labels = c("Remote Hire", 
                               "County Covid Cases/10K",
                               "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Dependent Mean Initially On-Site", sprintf("%2.2f",
                                                                         c(mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote Hire in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 6),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 6),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_callback.tex"))

#### .------------------------------------------------------------------- ######
### Table A.23 Selection % Transferred Table ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06")) %>%
  mutate(pct_transferred = 100-pct_handled)

raw <- felm(pct_transferred ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(pct_transferred ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(pct_transferred ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(pct_transferred ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(pct_transferred ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(pct_transferred ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage + msa_unemployment_rate |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(pct_transferred ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage + msa_unemployment_rate |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

N_workers <- df_selection_covid %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid %>% filter(onsite==1) %>% pull(pct_transferred) %>% mean()
mu_onsite_ch <- df_selection_covid %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(pct_transferred) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay,
          queue_pay_oo,
          queue_caregiver,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Call Transfer Rate"),
          covariate.labels = c("Initially Remote", 
                               "County Covid Cases/10K",
                               "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Unemployment Rate in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "msa_unemployment_rate",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "msa_unemployment_rate",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Pre Dependent Mean On-Site", sprintf("%2.1f",
                                                                   c(mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite,
                                                                     mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially Remote in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_pay)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 1), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_pay))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 6),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 6),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_pct_transferred.tex"))



#### .------------------------------------------------------------------- ######
### Table A.24 Selection Successful Calls Per Hour Table ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06")) 

raw <- felm(drr2_success_per_hour ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(drr2_success_per_hour ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(drr2_success_per_hour ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(drr2_success_per_hour ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(drr2_success_per_hour ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(drr2_success_per_hour ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(drr2_success_per_hour ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)


N_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- df_selection_covid%>% filter(!is.na(drr2_success_per_hour))  %>% filter(onsite==1) %>% pull(drr2_success_per_hour) %>% mean()
mu_onsite_ch <- df_selection_covid%>% filter(!is.na(drr2_success_per_hour))  %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(drr2_success_per_hour) %>% mean()
stargazer(raw,
          dem,
          queue,
          queue_covid,
          queue_pay,
          queue_pay_oo,
          queue_caregiver,
          type = "latex",
          digits =2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls with No Call Back per Hour"),
          covariate.labels = c("Remote Hire", 
                               "County Covid Cases/10K",
                               "Base Pay",
                               "Local Outside Option Pay in MSA",
                               "Mother",
                               "Father"),
          keep =  paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"),"$"),
          order = paste0("^", c("remote",
                                "covid_cases_per_10k",
                                "entry_pay_at_location",
                                "msa_csr_oo_mu_hourly_wage",
                                "d_mother",
                                "d_father"), "$"),
          add.lines = list(c("Dependent Mean Initially On-Site", sprintf("%2.2f",
                                                                         c(mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite,
                                                                           mu_onsite_ch))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote Hire in \\%", 
                             paste0("",round(100*coef(raw)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(dem)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_covid)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_pay_oo)["remote"]/mu_onsite, 2), "\\%"),
                             paste0("",round(100*coef(queue_caregiver)["remote"]/mu_onsite_ch, 2), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_covid))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_pay_oo))["remote",2]/mu_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue_caregiver))["remote",2]/mu_onsite_ch, 2))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Age x Gender x Post FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c("Call Queue FE", "","", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             rep(format(N_workers, big.mark = ","), 6),
                             format(N_workers_ch, big.mark = ",")),
                           c("\\# Initially On-site", 
                             rep(format(N_onsite_workers, big.mark = ","), 6),
                             format(N_onsite_workers_ch, big.mark = ",")),
                           c("\\# Already Remote", rep(format(N_remote_workers, big.mark = ","), 6),
                             format(N_remote_workers_ch, big.mark = ",")),
                           c("\\# Worker Days", 
                             format(raw$N, big.mark = ","),
                             format(dem$N, big.mark = ","),
                             format(queue$N, big.mark = ","),
                             format(queue_covid$N, big.mark = ","),
                             format(queue_pay$N, big.mark = ","),
                             format(queue_pay_oo$N, big.mark = ","),
                             format(queue_caregiver$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_calls_no_callback.tex"))


#### .------------------------------------------------------------------- ######
### Table A.25 Selection Heterogeneity ####
df_selection_covid <- full_df %>% 
  filter(dt >= as.Date("2020-04-06")) %>%
  mutate(tenure_high = tenure_low==F) %>% 
  mutate(parent = ifelse(d_father | d_mother, 1, 0)) 

queue <- felm(calls_per_working_hr ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_female <- felm(calls_per_working_hr ~ remote + remote : b_female  |  paste(b_female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_kids <- felm(calls_per_working_hr ~ remote + remote : parent + parent  |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_kids_gender <- felm(calls_per_working_hr ~ remote + remote : parent:b_female + remote : parent + parent + parent:b_female |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_carevier <- felm(calls_per_working_hr ~ remote + remote : caregiver + caregiver |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_tenure_low <- felm(calls_per_working_hr ~ remote + remote : tenure_high + tenure_high |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_tenure <- felm(calls_per_working_hr ~ remote + remote : tenure_at_covid_z + tenure_at_covid_z |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

call_success <- felm(drr2_success_per_hour ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
call_success_female <- felm(drr2_success_per_hour ~ remote + remote : b_female |  paste(b_female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
call_success_care <- felm(drr2_success_per_hour ~ remote + remote : caregiver + caregiver |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
call_success_kids <- felm(drr2_success_per_hour ~ remote + remote : parent + parent |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
call_success_tenure_low <- felm(drr2_success_per_hour ~ remote + remote : tenure_low + tenure_low |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
call_success_tenure <- felm(drr2_success_per_hour ~ remote + remote : tenure_at_covid_z + tenure_at_covid_z |  paste(female, round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

stargazer(queue_female, queue_kids, queue_tenure,
          call_success_female, call_success_kids, call_success_tenure,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Working Hour", "Calls Without Call Back/Working Hour"),
          keep = paste0("^", c("remote", "remote:b_female", 
                               "remote:parent", "remote:tenure_at_covid_z"), "$"),
          order = paste0("^", c("remote", "remote:b_female", 
                                "remote:parent", "remote:tenure_at_covid_z"), "$"),
          covariate.labels = c("Initially Remote", 
                               "Initially Remote x Female", 
                               "Initially Remote x Parent", 
                               "Initially Remote x Tenure (Z-Score)"),
          add.lines = list(c("Preferred Controls", rep("$\\checkmark$",8)),
                           c("Pre Mean On-Site, Control", 
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, female==0) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, caregiver==0, !is.na(caregiver)) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, tenure_low==0, !is.na(tenure_low)) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, female==0) %>% pull(drr2_success_per_hour) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, caregiver==0, !is.na(caregiver)) %>% pull(drr2_success_per_hour) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, tenure_low==0, !is.na(tenure_low)) %>% pull(drr2_success_per_hour) %>% mean())
                           ),
                           c("Pre Mean On-Site, Focal Group", 
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, female==1) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, caregiver==1, !is.na(caregiver)) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, tenure_low==1, !is.na(tenure_low)) %>% pull(calls_per_working_hr) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, female==1) %>% pull(drr2_success_per_hour) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, caregiver==1, !is.na(caregiver)) %>% pull(drr2_success_per_hour) %>% mean()),
                             sprintf("%2.1f",full_df %>% filter(onsite==1, post_covid==0, tenure_low==1, !is.na(tenure_low)) %>% pull(drr2_success_per_hour) %>% mean())
                           ),
                           c("\\# Control Workers", 
                             format(df_selection_covid %>% filter(onsite==1,!is.na(female), female==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(caregiver), caregiver==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(tenure_low), tenure_low==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(female), female==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(caregiver), caregiver==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(tenure_low), tenure_low==0) %>% pull(id_employee) %>% n_distinct(), big.mark = ",")
                           ),
                           c("\\# Focal Workers", 
                             format(df_selection_covid %>% filter(onsite==1,!is.na(female), female==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(caregiver), caregiver==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(tenure_low), tenure_low==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(female), female==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(caregiver), caregiver==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ","),
                             format(df_selection_covid %>% filter(onsite==1,!is.na(tenure_low), tenure_low==1) %>% pull(id_employee) %>% n_distinct(), big.mark = ",")
                           )),
          table.layout ="-dc#-t-a-s-",
          float = F,
          out = file.path(output.path, "covid_selection_het_aux_measures.tex"))



rm(firm_data, headcount, headcount_samp, df_post, df_selection_covid, 
   df_selection_pre_covid, df_selection_pre_covid_14,
   df_selection_ts, df_wfh, es_df, es_full, full_df, full_df_14, full_lew, hybrid_lewandowski, 
   hybrid_lewandowski_logit, lew, lew_sales, lewandowski, mas_pallais, mas_pallais_logit,
   promo_samp, summ_stats_df, wfh_lewandowski, wfh_lewandowski_logit, wfh_lewandowski_sales_logit, workers)
gc()
