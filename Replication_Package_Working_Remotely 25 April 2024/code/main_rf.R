#### -------------------- Read in Data ----------------------------- ######
# This is our main analysis sample for the diff-in-diff in productivity around the office closures.
# This limits to call-center workers answering calls on each day. 
full_df <- readRDS(file.path(derived.data.path, "analysis_df_slim.Rds"))

# For changing selection we want to be able to look at people hired after the 
# onset of the pandemic in mid-March 2020. 
# For all the other analyses, we exclude these workers
df_selection_ts <- readRDS(file.path(data.path, "analysis_df_full_slim.RDS"))

# For attendance as well as promotions and other career outcomes, we need the sample to include
# people who do not answer calls on any given day. 
headcount <- readRDS(file.path(data.path, "analysis_df_full_slim.RDS")) %>%
  filter(dt_hired < as.Date("2020-03-15"))


#### .------------------------------------------------------------------- ######
#### ----------------------- In text stats ----------------------------------------- ######
# footnote 
mean(!is.na(full_df$child_caregiver))
median(full_df$n_on_team)
mean(full_df$n_on_team)

#### .------------------------------------------------------------------- ######
#### ----------------------- Figure 1: Productivity DiD ----------------------------------------- ######
# Panel (a) shows three-week means of completed calls per hour scheduled to 
# be on the phone separately for originally on-site workers and already remote workers
# around the office closures. The means are reweighted to rebalance the sample to 
# match on call-type (L1/L2/L3), time-zone, and worker gender and age. Observations
# without matches are omitted from the sample. 
full_df %>% 
  filter(n_remote>0, n_onsite>0) %>%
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
ggsave(file.path(output.path, "covid_did_full_did_reweight.pdf"), width = 8, height = 4, dpi = 300)

# Panel (b) shows the dynamic difference-in-differences with our preferred controls 
# that limit comparisons to workers handling calls from the same queue 
# (defined by the date, type of call, and time-zone) and control for time-varying 
# shocks to workers of differences ages and genders. 
f1 <- felm(calls_per_working_hr ~ post_covid : onsite + onsite | id_employee +paste(age, female,post_covid) +paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(f1)
fink <- felm(calls_per_working_hr ~ onsite + dt_3week  +  dt_3week:onsite  |  id_employee +paste(age, female,post_covid) +paste(dt, call_type, time_zone) | 0 | id_employee, 
             data =full_df  %>% mutate( dt_3week=factor(dt_3week, levels = as.character(unique(c(as.Date("2020-03-01", "%Y-%m-%d"),unique(full_df$dt_3week)))))))
points <- summarise_fit(fink, "fink") %>%
  filter(str_detect(input, "onsite"), str_detect(input, "dt_.?week")) %>%
  mutate(dt_2week = as.Date(str_extract(input, "20(18|19|20)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
bind_rows(tibble(dt_2week=as.Date("2020-03-01"),
                 se = 0, coef = 0), points) %>% 
  #filter(dt_2week >= as.Date("2019-10-15")) %>%
  ggplot(aes(x  = dt_2week, y = coef, ymin = coef-1.96*se, ymax = coef + 1.96*se)) + 
  geom_rect(xmin = as.Date("2020-03-15"), xmax = as.Date("2020-04-06"),
            ymin=-Inf, ymax=Inf, fill = "grey90", color = "grey90", show.legend =F) + 
  geom_hline(yintercept = 0,  color = "grey") + 
  geom_point(color=g15c_colors[4]) + geom_ribbon(fill=g15c_colors[4],alpha = 0.3) + 
  geom_line(color=g15c_colors[4]) + 
  labs(x = "Week") + g15c_style + 
  scale_y_continuous(breaks = seq(-.8,0,by=.2)) + 
  scale_x_date(date_labels = "%b %Y",
               breaks = c(as.Date("2019-12-01"),
                          as.Date("2020-04-01"),
                          as.Date("2020-08-01"),
                          as.Date("2020-12-01")))  +
  annotate("text", label = summarise_fit_2d(f1, "") %>% filter(input == "post_covid:onsite") %>% mutate(res = paste(res_line1, res_line2, sep = "\n")) %>% pull(res),
           x = as.Date("2020-01-10"), y = -0.3, size = 5) + 
  labs(y = "Gap in Calls per Hour") 
ggsave(file.path(output.path, "event_finkel_basic_full_df.pdf"), width = 8, height = 4, dpi = 300)


#### .------------------------------------------------------------------- ######
#### ----------------------- Figure 2: Career ----------------------------------------- ######
diff_in_diff <- felm(sch_training_min ~ post_covid : onsite + onsite |  paste(dt, dt_hired_month) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                       mutate(sch_training_min = 30*sch_training_min) %>%
                       filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(diff_in_diff)
f1 <- felm(sch_training_min ~ post_covid : onsite  | paste(dt, dt_hired_month) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             mutate(post_covid = factor(post_covid, levels = c(0, 1), labels = c("Pre", "Post")),
                    sch_training_min = 30*sch_training_min) %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(f1)

data <- bind_rows(summarise_fit(f1, "gap") %>%
                    mutate(time = "Diff-in-Diff",
                           yend = coef(f1)["post_covidPost:onsite"]),
                  summarise_fit(f1, "gap") %>%
                    mutate(time = str_extract(input, "Pre|Post"))) %>%
  mutate(time= factor(time,
                      levels = c("Pre", "Post", "Diff-in-Diff"),
                      labels  = c("Pre\nClosure",
                                  "Post\nClosure",
                                  "Diff-in-Diff"))) %>%
  mutate(outcome = "New Skill Training\nMin. Per Month\n")

data %>%
  ggplot(aes(x = time, y = coef, ymin = coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, 
             color = "grey50")+
  geom_errorbar(data = data %>%
                  filter(time != "Diff-in-Diff"), width = 0.5, size = 1, color = g15c_colors[4]) + 
  geom_point(color = g15c_colors[4], size = 3) + 
  geom_segment(data = data %>%
                 filter(str_detect(input, "Pre"),
                        time == "Diff-in-Diff"), 
               aes(x = time,
                   y = coef, 
                   xend = time, 
                   yend = yend),
               arrow = arrow(length = unit(0.5, "cm")),
               size = 1, position = position_dodge(width=0.5)) +
  facet_grid(.~ outcome) +
  xlim("Pre\nClosure",
       "Post\nClosure",
       "Diff-in-Diff") + 
  g15c_style_big + 
  labs(x = "", y = "On-Site vs. Remote Gap") + 
  annotate("text", label = summarise_fit_2d(diff_in_diff, "diff_in_diff") %>%
             filter(input == "post_covid:onsite") %>%
             mutate(res = paste(res_line1, res_line2, sep = "\n")) %>%
             pull(res), x ="Diff-in-Diff",
           y = 32.5, size = 7.5) + ylim(-20, 40) + 
  theme(strip.text = element_text(size = 25, face = "plain"))
ggsave(file.path(output.path, "covid_did_skill_training_simple.pdf"), width = 5, height = 7.5, dpi = 300)


diff_in_diff <- felm(sch_90_meeting_n ~ post_covid : onsite + onsite |  paste(dt, dt_hired_month) + paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
                       mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
                       filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(diff_in_diff)
f1 <- felm(sch_90_meeting_n ~ post_covid : onsite  | paste(dt, dt_hired_month) +  paste(dt, call_type, time_zone) | 0 | id_employee, data =full_df %>%
             mutate(sch_90_meeting_n=60*30*(sch_90_meeting_n>0),) %>%
             mutate(post_covid = factor(post_covid, levels = c(0, 1), labels = c("Pre", "Post"))) %>%
             filter(dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
summary(f1)

data <- bind_rows(summarise_fit(f1, "gap") %>%
                    mutate(time = "Diff-in-Diff",
                           yend = coef(f1)["post_covidPost:onsite"]),
                  summarise_fit(f1, "gap") %>%
                    mutate(time = str_extract(input, "Pre|Post"))) %>%
  mutate(time= factor(time,
                      levels = c("Pre", "Post", "Diff-in-Diff"),
                      labels  = c("Pre\nClosure",
                                  "Post\nClosure",
                                  "Diff-in-Diff"))) %>%
  mutate(outcome = "Manager One-on-One\nMin. Per Month\n")

data %>%
  ggplot(aes(x = time, y = coef, ymin = coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, 
             color = "grey50")+
  geom_errorbar(data = data %>%
                  filter(time != "Diff-in-Diff"), width = 0.5, size = 1, color = g15c_colors[4]) + 
  geom_point(color = g15c_colors[4], size = 3) + 
  geom_segment(data = data %>%
                 filter(str_detect(input, "Pre"),
                        time == "Diff-in-Diff"), 
               aes(x = time,
                   y = coef, 
                   xend = time, 
                   yend = yend),
               arrow = arrow(length = unit(0.5, "cm")),
               size = 1, position = position_dodge(width=0.5)) +
  facet_grid(.~ outcome) +
  xlim("Pre\nClosure",
       "Post\nClosure",
       "Diff-in-Diff") + 
  g15c_style_big + 
  labs(x = "", y = "On-Site vs. Remote Gap") + 
  annotate("text", label = summarise_fit_2d(diff_in_diff, "diff_in_diff") %>%
             filter(input == "post_covid:onsite") %>%
             mutate(res = paste(res_line1, res_line2, sep = "\n")) %>%
             pull(res), x ="Diff-in-Diff",
           y = 12.5, size = 7.5) + ylim(-5, 15) + 
  theme(strip.text = element_text(size = 25, face = "plain"))
ggsave(file.path(output.path, "covid_did_manager_one_on_one_simple.pdf"), width = 5, height = 7.5, dpi = 300)


headcount_samp <- headcount %>%
  # limit to workers who were ever in our main sample
  filter(id_employee %in% c(full_df$id_employee)) %>%
  # limit to workers who are either on-site or hired to be remote
  filter(start_remote=="Start Remote" | loc_remote==F) %>% 
  # limit to the 6-month bandwidth around the office closures
  filter(dt_week >= floor_date(as.Date("2020-03-15") - 6*30),
         dt_week <= floor_date(as.Date("2020-04-06") + 6*30))

diff_in_diff <- felm(promoted_to_advanced ~ post_covid : onsite + onsite |  paste(dt, lag_call_type, time_zone) + paste(dt, dt_hired_month) | 0 | id_employee, data =headcount_samp %>%
                       mutate(promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
                       # Limit to people who are currently promoted or have not yet been promoted
                       filter(csr_level %in% c("Associate", "Standard") | 
                                promoted_to_advanced>0, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))
f1 <- felm(promoted_to_advanced ~ post_covid : onsite  | paste(dt, lag_call_type, time_zone) +  paste(dt, dt_hired_month) | 0 | id_employee, data =headcount_samp %>%
             mutate(promoted_to_advanced = 30*100*(promoted_to_advanced)) %>%
             mutate(post_covid = factor(post_covid, levels = c(0, 1), labels = c("Pre", "Post"))) %>%
             # Limit to people who are currently promoted or have not yet been promoted
             filter(csr_level %in% c("Associate", "Standard") | 
                      promoted_to_advanced>0, dt >= as.Date("2020-04-06") | dt < as.Date("2020-03-15")))

data <- bind_rows(summarise_fit(f1, "gap") %>%
                    mutate(time = "Diff-in-Diff",
                           yend = coef(f1)["post_covidPost:onsite"]),
                  summarise_fit(f1, "gap") %>%
                    mutate(time = str_extract(input, "Pre|Post"))) %>%
  mutate(time= factor(time,
                      levels = c("Pre", "Post", "Diff-in-Diff"),
                      labels  = c("Pre\nClosure",
                                  "Post\nClosure",
                                  "Diff-in-Diff"))) %>%
  mutate(outcome = "% Promoted\nEach Month\n")

data %>%
  ggplot(aes(x = time, y = coef, ymin = coef-1.96*se, ymax = coef+1.96*se)) + 
  geom_hline(yintercept = 0, 
             color = "grey50")+
  geom_errorbar(data = data %>%
                  filter(time != "Diff-in-Diff"), width = 0.5, size = 1, color = g15c_colors[4]) + 
  geom_point(color = g15c_colors[4], size = 3) + 
  geom_segment(data = data %>%
                 filter(str_detect(input, "Pre"),
                        time == "Diff-in-Diff"), 
               aes(x = time,
                   y = coef, 
                   xend = time, 
                   yend = yend),
               arrow = arrow(length = unit(0.5, "cm")),
               size = 1, position = position_dodge(width=0.5)) +
  facet_grid(.~ outcome) +
  xlim("Pre\nClosure",
       "Post\nClosure",
       "Diff-in-Diff") + 
  g15c_style_big + 
  labs(x = "", y = "On-Site vs. Remote Gap") + 
  annotate("text", label = summarise_fit_2d(diff_in_diff, "diff_in_diff") %>%
             filter(input == "post_covid:onsite") %>%
             mutate(res = paste(res_line1, res_line2, sep = "\n")) %>%
             pull(res), x ="Diff-in-Diff",
           y = 5, size = 7.5) + ylim(-4, 6) + 
  theme(strip.text = element_text(size = 25, face = "plain"))
ggsave(file.path(output.path, "covid_did_promoted_to_advanced_simple.pdf"), width = 5, height = 7.5, dpi = 300)


# Expand headcount long to not condition on staying at the firm
workers <- headcount %>%
  filter(dt_hired <= as.Date("2020-03-15"),
         dt_hired >= as.Date("2018-07-01"),
         ever_associate,
         loc_remote == F | start_remote == "Start Remote") %>%
  group_by(id_employee, dt_hired, start_remote) %>%
  summarise(count=n(),
            dt_terminated = min(as.Date(ifelse(terminated==1, dt, NA)), na.rm = T),
            terminated = max(terminated)) %>%
  ungroup() %>%
  mutate(days_to_closure = as.numeric(as.Date("2020-03-15") - dt_hired + 1)) %>%
  uncount(days_to_closure, .id = "days_in_co") %>%
  mutate(dt = dt_hired + days_in_co) %>%
  left_join(headcount %>% select(id_employee, dt, promoted_worker, csr_level, senior),
            by = c("dt", "id_employee")) %>%
  fill(promoted_worker, senior, .direction = "down")

promoted_fit <- felm(promoted_worker ~ `days_in_co_RemoteB`  + `days_in_co_Remote` + `days_in_co_On-Site`-1 | 0 | 0 | id_employee, 
                     data = workers %>% 
                       mutate(promoted_worker = 100*promoted_worker) %>%
                       mutate(days_in_co = 28*round((floor_date(dt, unit = "week") - 
                                                       floor_date(dt_hired, unit = "week"))/28)) %>%
                       mutate(`days_in_co_RemoteB` = ifelse(start_remote != "Start On-Site" & (days_in_co/7 == 0), 1, 0),
                              `days_in_co_On-SiteB` = ifelse(start_remote == "Start On-Site" & (days_in_co/7 == 0), 1, 0),
                              `days_in_co_Remote` = factor(ifelse(start_remote != "Start On-Site", days_in_co/7, 0), levels = c(0:96)),
                              `days_in_co_On-Site` = factor(ifelse(start_remote == "Start On-Site", days_in_co/7, 0), levels = c(0:96))))
bind_rows(tibble(coef = coef(summary(promoted_fit))[1,1], 
                 se = 0,input = "On-Site:days_in_co0",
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
             fill = `Initial Job`, group = `Initial Job`, shape=`Initial Job`, linetype = `Initial Job`)) + 
  g15c_style + 
  geom_ribbon(alpha = 0.3, show.legend = F) + #theme(legend.position="right") + 
  geom_point(aes(color = `Initial Job`, shape = `Initial Job`)) + 
  geom_hline(yintercept = 0) + 
  geom_line(aes(color = `Initial Job`)) + 
  labs(x = "Months after Hire", y = "% Promoted") + ann_x + ann_y + 
  scale_shape_manual(values = g15c_shapes[c(1,2,1,2)]) + 
  theme(legend.background = element_blank(),
        legend.box.background = element_rect(colour = "grey70"),
        legend.position = c(0.135, 0.8)) # shape = "none",, linetype = "none", shape = "none", color = "none")
ggsave(file.path(output.path, sprintf("promotion_trajectory_by_remote_unconditional.pdf")), width = 8, height = 3, dpi = 300)



#### .------------------------------------------------------------------- ######
#### ----------------------- Figure 3: Selection ----------------------------------------- ######
fit <- felm(completed_calls_per_sch_hr ~ remote | paste(round(age), female) + paste(dt,time_zone,call_type) | 0 | id_employee, 
            full_df %>% filter(post_covid==1, dt >= as.Date("2020-04-06")))
N_remote <- full_df %>% filter(post_covid==1, dt >= as.Date("2020-04-06")) %>% filter(remote==1) %>% pull(id_employee) %>% n_distinct()
N_onsite <- full_df %>% filter(post_covid==1, dt >= as.Date("2020-04-06")) %>% filter(remote==0) %>% pull(id_employee) %>% n_distinct()
mu_calls <- full_df %>% filter(onsite==1, post_covid==0) %>% pull(completed_calls_per_sch_hr) %>% mean(na.rm=T)
mu_calls_remote <- full_df %>% filter(onsite==0, post_covid==1) %>% pull(completed_calls_per_sch_hr) %>% mean(na.rm=T)
mu_calls_onsite <- full_df %>% filter(onsite==1, post_covid==1) %>% pull(completed_calls_per_sch_hr) %>% mean(na.rm=T)
full_df %>%
  filter(post_covid==1, dt >= as.Date("2020-04-06")) %>%
  mutate(completed_calls_per_sch_hr = ifelse(completed_calls_per_sch_hr>=quantile(completed_calls_per_sch_hr, 0.999, na.rm=T),quantile(completed_calls_per_sch_hr, 0.999, na.rm=T), completed_calls_per_sch_hr)) %>%
  mutate(`Initial Job` = factor(ifelse(start_remote %in% c("Start On-Site"), "On-Site",
                                       "Remote"), levels = c("On-Site", "Remote"))) %>%
  ggplot(aes(fill = `Initial Job`, x = completed_calls_per_sch_hr, 
             y = ..density..)) + 
  geom_histogram(alpha = 0.5, bins = 50, position="identity") +
  scale_fill_manual(values = g15c_colors[c(2,1)]) + 
  geom_text(data = tibble(x = 9, y = 0.2,
                          label = summarise_fit_2d(fit, "diff") %>% filter(input=="remote") %>%
                            mutate(res = paste("Conditional Gap = ", paste(res_line1, res_line2, paste0("  [", round(100*summarise_fit(fit, "diff") %>% pull(coef)/mu_calls, 1), "%]"), sep = "\n                            "))) %>% pull(res),
                          `Initial Job` = "On-Site"),
            aes(x = x, y = y, label = label), color = "black") + 
  g15c_style + labs (x = "Calls per Hour", y = "Density") + 
  geom_hline(yintercept = 0)
ggsave(file.path(output.path, "covid_dis_calls_per_hr_historgram_6mo.pdf"), width = 8, height = 4.5, dpi = 300)



#### .------------------------------------------------------------------- ######
#### ----------------------- Figure 4: Changing Selection ----------------------------------------- ######
# Include workers hired after the pandemic to look at how selection changes
df_post <- df_selection_ts %>%
  filter(dt >= as.Date("2020-04-06")) %>%
  filter(completed_calls_per_sch_hr>0,
         completed_calls_per_sch_hr<=15,
         dt_hired >= as.Date("2018-07-01"),
         (loc_remote==F | start_remote == "Start Remote")) %>%
  mutate(calls_per_working_hr = completed_calls_per_sch_hr) %>%
  mutate(call_type = ifelse(!is.na(call_type), call_type, case_when(csr_level=="Associate" ~ "L1", csr_level=="Standard" ~ "L2", csr_level == "Senior" ~ "L3"))) %>%
  filter(call_type %in% c("L1", "L2", "L3")) 
delta <- felm(completed_calls_per_sch_hr  ~ dt_hired_season:remote | paste(female,age) + dt_hired_season + paste(dt,call_type,time_zone) | 0 | id_employee, data = df_post %>%
                filter(dt_hired_season < as.Date("2021-06-01"),
                       dt_hired_season >= as.Date("2019-09-01")) %>%
                mutate(dt_hired_season = factor(dt_hired_season)))
points <- summarise_fit(delta, "diff") %>%
  filter(str_detect(input, "remote"), str_detect(input, "dt_hired")) %>%
  mutate(dt_hired = as.Date(str_extract(input, "20(19|20|21)\\-[0-9][0-9]\\-[0-9][0-9]"), "%Y-%m-%d"))
points %>%
  filter(!is.na(coef), !is.na(dt_hired)) %>%
  ggplot(aes(x = dt_hired, y = coef, ymin=coef-1.96*se, ymax = coef+1.96*se))+ 
  geom_hline(yintercept = 0, color = "grey50") + 
  geom_point(color=g15c_colors[1], size = 1.5) + 
  geom_errorbar(color=g15c_colors[1], width = 15, size = 0.75) + g15c_style + 
  labs(x = "Hired Month",y = "Gap Between Remote and 'On-Site' Hires") + 
  geom_vline(xintercept = as.Date("2020-04-01"), linetype = "dashed", color = "grey50")
ggsave(file.path(output.path, "covid_selection_fade_out.pdf"), width = 8, height = 6, dpi = 300)


#### .------------------------------------------------------------------- ######
#### Table 1: Summary Stats ####
summ_stats_df <- full_df %>%
  mutate(`Calls/Scheduled Hour` = calls_per_working_hr,
         `% On Phone When Scheduled` = 100*sh_on_phone,
         `Min. Per Call` = complete_call_avg_duration,
         `Hold Min. Per Call` = not_ready_per_call,
         `Satisfaction Rating` = csat_avg,
         `% Call Back within Two Days` = 100*(1-drr2_avg),
         `Entry Wage` = entry_pay_at_location, 
         `MSA CSR Wage` = msa_csr_mu_hourly_wage,
         `MSA Adjacent-CSR Wage` = msa_csr_oo_non_csr_mu_hourly_wage,
         `MSA Outside Option Wage` = msa_csr_oo_mu_hourly_wage,
         `Local Unemployment Rate` = msa_unemployment_rate,
         `Covid Cases Per 10K` = covid_cases_per_10k,
         `Firm Tenure` = days_in_co ,
         `% Female` = 100*female,
         Age = age,
         `% Parent` = 100*child_caregiver,
         `% Mother` = 100*child_caregiver*female) %>%
  mutate(type = as.character(start_remote),
         time = ifelse(post_covid==1, "Post Covid", "Pre Covid")) %>%
  select(id_employee, type, time, `Calls/Scheduled Hour`, 
         `% On Phone When Scheduled`, `Min. Per Call`, `Satisfaction Rating`,`Hold Min. Per Call`,
         `% Call Back within Two Days`,   `Entry Wage`, `MSA CSR Wage`, `MSA Outside Option Wage`, 
         `Local Unemployment Rate`, `Covid Cases Per 10K`,
         `Firm Tenure`,`% Female`, Age, `% Parent`, `% Mother`, caregiver, n_kids_at_home)

summ_stats <- bind_rows(summ_stats_df %>% mutate(type = "All Workers", time = "All"), 
                        summ_stats_df) %>%
  mutate(type = factor(type, levels  = c("All Workers",  "Start On-Site", "Start Remote"))) %>%
  mutate(time = factor(time, levels  = c("All",  "Pre Covid", "Post Covid"))) %>%
  group_by(type, time) %>%
  mutate(N = n_distinct(id_employee),
         `N with Caregiving Info` = n_distinct(ifelse(is.na(caregiver), NA,id_employee), na.rm = T),
         `N with Survey Responses` = n_distinct(ifelse(is.na(n_kids_at_home), NA,id_employee), na.rm = T),
         `N with Parenting Info` = n_distinct(ifelse(is.na(`% Parent`), NA,id_employee), na.rm = T)) %>%
  ungroup() %>% 
  select(-caregiver, -n_kids_at_home) %>%
  select(-id_employee) %>%
  group_by(type, time) %>%
  summarise_all(mean, na.rm = T) %>%
  ungroup() 

res <- NULL
for(outcome in summ_stats %>% select(-starts_with("N"), -time,-type) %>% names()) {
  
  pre_fit <- felm(as.formula(sprintf("`%s` ~ type | 0 | 0 | id_employee", outcome)),
                  data = summ_stats_df %>% filter(time=="Pre Covid") %>%
                    mutate(type = factor(type, levels = c("Start Remote", "Start On-Site"))))
  
  post_fit <- felm(as.formula(sprintf("`%s` ~ type | 0 | 0 | id_employee", outcome)),
                   data = summ_stats_df %>% filter(time=="Post Covid") %>%
                     mutate(type = factor(type, levels = c("Start Remote", "Start On-Site"))))
  
  did <- felm(as.formula(sprintf("`%s` ~ type : post_covid + type + post_covid | 0 | 0 | id_employee", outcome)),
              data = summ_stats_df %>% 
                mutate(post_covid = ifelse(time=="Post Covid", 1, 0),
                       type = factor(type, levels = c( "Start Remote", "Start On-Site"))))
  res <- bind_rows(res,
                   summarise_fit(pre_fit, outcome) %>% mutate(time="Pre Covid"),
                   summarise_fit(post_fit, outcome) %>% mutate(time="Post Covid"), 
                   summarise_fit(did, outcome) %>% mutate(time="Diff-in-Diff"))  
}
summ_stats <- summ_stats %>%
  pivot_longer(names(summ_stats %>% select(-type,-time)), names_to = "outcome",
               values_to = "val")
res <- res %>%
  mutate(input = str_replace(input, "type", "")) %>%
  rename(type= input,
         outcome = fit_type)

pivoted <- summ_stats %>% 
  mutate(res = ifelse(str_detect(outcome, "^N"),
                      sprintf("%2.0f", val), sprintf("%2.1f", val))) %>%
  select(-val) %>% 
  pivot_wider(id_cols = "outcome", names_from = c("type", "time"), values_from = "res")%>%
  mutate(line = 1) 

# add in deltas
pivoted <- pivoted  %>% 
  left_join(
    res %>% filter(type == "Start On-Site", time %in% c("Post Covid", "Pre Covid")) %>% 
      mutate(res = sprintf("%2.2f%s", coef, stars)) %>% select(outcome, res, time) %>% 
      mutate(type = "Delta") %>% 
      pivot_wider(id_cols = "outcome", names_from = c("time"), values_from = "res") %>% 
      rename(delta_pre_covid = `Pre Covid`,
             delta_post_covid = `Post Covid`),
    by = "outcome")

# add in diff in diff
pivoted <- pivoted  %>% 
  left_join( res %>% filter(type == "Start On-Site:post_covid", time %in% c("Diff-in-Diff")) %>% 
               mutate(res = sprintf("%2.2f%s", coef, stars)) %>% select(outcome, res, time) %>% 
               select(-time) %>% rename(`Delta - Delta` = res),
             by = "outcome")

# add in std errors
pivoted <- pivoted %>% 
  bind_rows(
    res %>% filter(type == "Start On-Site", time %in% c("Post Covid", "Pre Covid")) %>% 
      mutate(res = sprintf("(%2.2f)", se)) %>% select(outcome, res, time) %>% 
      mutate(type = "Delta") %>% 
      pivot_wider(id_cols = "outcome", names_from = c("time", "type"), values_from = "res") %>% 
      mutate(line = 2) %>% 
      rename(delta_pre_covid = `Pre Covid_Delta`,
             delta_post_covid = `Post Covid_Delta`) %>% 
      left_join(
        res %>% filter(type == "Start On-Site:post_covid", time %in% c("Diff-in-Diff")) %>% 
          mutate(res = sprintf("(%2.2f)", se)) %>% select(outcome, res) %>% 
          rename(`Delta - Delta` = res),
        by = "outcome")
  )

#format
pivoted <- pivoted %>% 
  filter(!(outcome %in% c("Local Unemployment Rate", "MSA Outside Option Wage"))) %>% 
  mutate(outcome = factor(outcome,
                          levels = c("Calls/Scheduled Hour", 
                                     # "Calls", "Hours Scheduled for Calls", "Hours Scheduled for Emails",
                                     "% On Phone When Scheduled", 
                                     "Min. Per Call", 
                                     "Hold Min. Per Call",
                                     "% Call Back within Two Days",  
                                     "Satisfaction Rating",
                                     "Entry Wage", "MSA CSR Wage", #"Local Unemployment Rate",
                                     "Covid Cases Per 10K", "Firm Tenure","% Female",
                                     "Age", "% Parent", "% Mother", "N", "N with Caregiving Info",
                                     "N with Survey Responses",
                                     "N with Parenting Info"),
                          labels = c("Calls/Scheduled Hour", #"Calls", "Hours Scheduled for Calls", "Hours Scheduled for Emails",
                                     "\\% On Phone when Scheduled", 
                                     "Min. Per Call", 
                                     "Hold Min. Per Call",
                                     "\\% Call Back within Two Days",  
                                     "Satisfaction Rating",
                                     "Entry Wage", "MSA CSR Wage",  #"Local Unemployment Rate",
                                     "Covid Cases Per 10K", "Firm Tenure", "\\% Female",
                                     "Age", "\\% Parent", "\\% Mother", 
                                     "\\# Workers",
                                     "\\# Caregiving Respondents",
                                     "\\# Our Survey Respondents",
                                     "\\# With Parenting Info"))) %>% 
  arrange(outcome)


pivoted <- pivoted %>% 
  clean_names() %>% 
  mutate(across(c("all_workers_all", "start_on_site_pre_covid", "start_remote_pre_covid", "delta_pre_covid",
                  "start_on_site_post_covid", "start_remote_post_covid", "delta_post_covid", "delta_delta"), ~ case_when(is.na(.x) ~ "", T~.x))) %>% 
  mutate(outcome = ifelse(line == 2, "", as.character(outcome))) %>% 
  mutate(` ` = cumsum(ifelse(line == 1, 1, 0)),
         ` ` = ifelse(line==2, "", ` `)) %>% 
  rename(`  ` = outcome) %>% 
  select(` `, `  `, all_workers_all, start_on_site_pre_covid, start_remote_pre_covid, delta_pre_covid,
         start_on_site_post_covid, start_remote_post_covid, delta_post_covid, delta_delta)


addtorow <- list(pos = list(0, 1*2, 3*2, 6*2, 9*2, 14*2),
                 command = c("& & & \\multicolumn{3}{c}{\\underline{Before the Closures}} & \\multicolumn{3}{c}{\\underline{After the Closures}} & \\\\
                             && All  & Initially & Initially & & Initially & Initially & \\\\
                             && Workers  & On-Site & Remote & $\\Delta_0$ & On-Site & Remote & $\\Delta_1$ & $\\Delta_1 - \\Delta_0$ \\\\",
                             "\\\\[-3ex] \\multicolumn{2}{l|}{\\underline{\\textbf{Call Quantity Components}}} &&& \\\\ &&& \\\\[-1ex]",
                             "\\\\[-3ex] \\multicolumn{2}{l|}{\\underline{\\textbf{Call Quality Metrics}}} &&& \\\\ &&& \\\\[-1ex]",
                             "\\\\[-3ex] \\multicolumn{2}{l|}{\\underline{\\textbf{Local Traits}}} &&& \\\\ &&& \\\\[-1ex]",
                             "\\\\[-3ex] \\multicolumn{2}{l|}{\\underline{\\textbf{Worker Traits}}} &&& \\\\ &&& \\\\[-1ex]",
                             "&&& \\\\[-1ex]"))


print(xtable(pivoted ,
             align = "lll|cccccccc"), 
      include.rownames = F, 
      add.to.row=addtorow,type = "latex", 
      booktabs = T,
      include.colnames = F,
      sanitize.text.function = identity,
      format.args = list(big.mark = ",", decimal.mark = "."), 
      file = file.path(output.path, "summary_statistics_paper.tex"))

#### .------------------------------------------------------------------- ######
#### Table 2: Productivity DiD ####
raw <- felm(calls_per_working_hr ~ post_covid : onsite + onsite  + post_covid |   0 | 0 | id_employee, data =full_df %>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(raw)
dem <- felm(calls_per_working_hr ~ post_covid : onsite + onsite   |   paste(post_covid,female,age)  | 0 | id_employee, data =full_df%>%
              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(dem)
queue <- felm(calls_per_working_hr ~ post_covid : onsite + onsite    |  paste(post_covid,female,age) + paste(dt, time_zone, call_type)| 0 | id_employee, data =full_df %>%
                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(queue)
indiv_queue <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                      filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(indiv_queue)
indiv_queue_covid <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k   + covid_deaths_per_100k  | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                            filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(indiv_queue_covid)
indiv_queue_covid_child_care <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + d_father:post_covid + d_mother:post_covid  | id_employee + paste(dt, time_zone, call_type)+paste(post_covid,female,age) | 0 | id_employee, data =full_df %>%
                                       filter(post_covid == 0 | dt >= as.Date("2020-04-06"))) #  + covid_deaths_per_100k
summary(indiv_queue_covid_child_care)

indiv_queue_covid_unemp <- felm(calls_per_working_hr ~ post_covid : onsite   + covid_cases_per_10k + msa_unemployment_rate     | id_employee +  paste(post_covid,female,age) +  paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                  filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(indiv_queue_covid_unemp)

N_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_pre_onsite <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
mu_pre_onsite_ch <- full_df %>% 
  filter(post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
stargazer(raw,
          dem,
          queue,
          indiv_queue,
          indiv_queue_covid,
          indiv_queue_covid_child_care,
          type = "latex",
          digits=2,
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
          add.lines = list(c("Pre Dependent Mean On-Site", sprintf("%2.1f",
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
                             paste0("",round(100*coef(indiv_queue_covid_child_care)["post_covid:onsite"]/mu_pre_onsite_ch, 1), "\\%")),
                           c("", 
                             sprintf("(%2.2f)",round(100*coef(summary(raw))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(dem))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(queue))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid))["post_covid:onsite",2]/mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(indiv_queue_covid_child_care))["post_covid:onsite",2]/mu_pre_onsite_ch, 1))),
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
                             format(indiv_queue_covid_child_care$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-dc#-t-as-",
          float = F,
          out = file.path(output.path, "covid_did_donut.tex"))


#### .------------------------------------------------------------------- ######
#### Table 3: Quality DiD ####
full_df <- full_df %>%
  mutate(drr2_success_per_hour = drr2_success/(potential_queue_work_time/60)) %>% 
  mutate(pct_2day_call_back = 100*(1-drr2_avg))


calls <- felm(calls_per_working_hr ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(calls)
pct_on_phone <- felm(pct_on_phone ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                       filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(pct_on_phone)
complete_call_avg_duration <- felm(complete_call_avg_duration ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                     filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(complete_call_avg_duration)
csat_avg <- felm(csat_avg ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                   filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(csat_avg)
not_ready_per_call <- felm(not_ready_per_call ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                             filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(not_ready_per_call)
drr2_avg <- felm(pct_2day_call_back ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                   filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(drr2_avg)
call_success <- felm(drr2_success_per_hour ~ post_covid : onsite  | id_employee +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                       filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(call_success)

pct_on_phone_N_workers <- full_df %>% filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()

complete_call_avg_duration_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- full_df %>% filter(!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- full_df %>% filter(!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- full_df %>% filter(!is.na(not_ready_per_call), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- full_df %>% filter(!is.na(not_ready_per_call), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- full_df %>% filter(!is.na(not_ready_per_call), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- full_df %>% filter(!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- full_df %>% filter(!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(pct_on_phone,
          complete_call_avg_duration,
          not_ready_per_call,
          drr2_avg,
          csat_avg,
          call_success,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("\\% On Phone", "Min./Call", 
                             "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially On-Site x Post", "Initially On-Site",
                               "Post"),
          column.labels = c("Decomposition", "Call Quality"),
          column.separate = c(2,3),
          keep =  paste0("^", c("post_covid:onsite", "onsite", "post_covid"),"$"),
          order = paste0("^", c("post_covid:onsite", "onsite", "post_covid"), "$"),
          add.lines = list(c("Pre Mean On-Site", sprintf("%2.1f",
                                                         c(pct_on_phone_mu_pre_onsite,
                                                           complete_call_avg_duration_mu_pre_onsite,
                                                           not_ready_per_call_mu_pre_onsite,
                                                           drr2_avg_mu_pre_onsite,csat_avg_mu_pre_onsite,
                                                           call_success_mu_pre_onsite))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially On-Site x Post in \\%", 
                             paste0("",round(100*coef(pct_on_phone)["post_covid:onsite"]/pct_on_phone_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(complete_call_avg_duration)["post_covid:onsite"]/complete_call_avg_duration_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_per_call)["post_covid:onsite"]/not_ready_per_call_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_avg)["post_covid:onsite"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg)["post_covid:onsite"]/csat_avg_mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(call_success)["post_covid:onsite"]/call_success_mu_pre_onsite, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone))["post_covid:onsite",2]/pct_on_phone_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration))["post_covid:onsite",2]/complete_call_avg_duration_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_per_call))["post_covid:onsite",2]/not_ready_per_call_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_avg))["post_covid:onsite",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg))["post_covid:onsite",2]/csat_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(call_success))["post_covid:onsite",2]/call_success_mu_pre_onsite, 1))),
                           c("", "", "", "")),
          table.layout ="-cd#-t-sa-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_stacked.tex"))

file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_stacked.tex"))
write_file(str_replace(file, "....\\% On Phone...Min..Call...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "\\\\cline{2-3} \\\\cline{4-6} \\\\\\\\[-1.8ex] 
                       & \\\\% On & \\\\underline{Min.}  & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Phone & Call  & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_did_donut_aux_measures_stacked.tex"))

file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_stacked.tex"))
write_file(str_replace(file, "Initially On-Site x Post", "Initially On-Site x Post\\\\color{white}{ x Low Tenure}"),
           file = file.path(output.path,"covid_did_donut_aux_measures_stacked.tex"))

call_tenure_low <- felm(calls_per_working_hr ~  post_covid : onsite : tenure_low | id_employee +  paste(post_covid, tenure_low) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
pct_on_phone_tenure_low <- felm(pct_on_phone ~  post_covid : onsite : tenure_low | id_employee+  paste(post_covid, tenure_low)  +  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                  filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(pct_on_phone_tenure_low)
complete_call_avg_duration_tenure_low <- felm(complete_call_avg_duration ~  post_covid : onsite : tenure_low | id_employee +  paste(post_covid, tenure_low) +paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                                filter(!is.na(pct_on_phone), post_covid == 0 | dt >= as.Date("2020-04-06")))
summary(complete_call_avg_duration_tenure_low)
csat_avg_tenure_low <- felm(csat_avg ~ post_covid : onsite : tenure_low | paste(tenure_low, post_covid) +  id_employee +  paste(post_covid, tenure_low) +paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                              filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
not_ready_tenure_low <- felm(not_ready_per_call ~ post_covid : onsite : tenure_low | id_employee +  paste(post_covid, tenure_low) +paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                               filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
drr2_tenure_low <- felm(pct_2day_call_back ~ post_covid : onsite : tenure_low | id_employee +  paste(post_covid, tenure_low) +paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                          filter(post_covid == 0 | dt >= as.Date("2020-04-06")))
call_success_tenure_low <- felm(drr2_success_per_hour ~ post_covid : onsite : tenure_low | id_employee +  paste(post_covid, tenure_low) + paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =full_df %>%
                                  filter(post_covid == 0 | dt >= as.Date("2020-04-06")))

calls_per_working_hr_N_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_remote_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==F) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_N_onsite_workers <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==T) %>% pull(id_employee) %>% n_distinct()
calls_per_working_hr_mu_pre_onsite_low <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==1) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()
calls_per_working_hr_mu_pre_onsite_high <- full_df %>% filter(!is.na(calls_per_working_hr), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==0) %>% filter(post_covid==0,onsite==1) %>% pull(calls_per_working_hr) %>% mean()

pct_on_phone_N_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==T) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==F) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_mu_pre_onsite_low <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==1) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()
pct_on_phone_mu_pre_onsite_high <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==0) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()

complete_call_avg_duration_N_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_remote_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==T) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_onsite_workers <- full_df %>% filter(!is.na(pct_on_phone), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), loc_remote==F) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_mu_pre_onsite_low <- full_df %>% filter(!is.na(complete_call_avg_duration), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==1) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()
complete_call_avg_duration_mu_pre_onsite_high <- full_df %>% filter(!is.na(complete_call_avg_duration), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06"), tenure_low==0) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()

csat_avg_N_workers <- full_df %>% filter(!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- full_df %>% filter(loc_remote==T, !is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- full_df %>% filter(loc_remote==F,!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite_low <- full_df %>% filter(!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==1) %>% pull(csat_avg) %>% mean()
csat_avg_mu_pre_onsite_high <- full_df %>% filter(!is.na(csat_avg), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==0) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- full_df %>% filter(!is.na(not_ready_per_call), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- full_df %>% filter(loc_remote==T,!is.na(not_ready_per_call), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- full_df %>% filter(loc_remote==F,!is.na(not_ready_per_call), !is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite_low <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==1) %>% pull(not_ready_per_call) %>% mean()
not_ready_per_call_mu_pre_onsite_high <- full_df %>% filter(!is.na(not_ready_per_call),!is.na(tenure_low), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==0) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- full_df %>% filter(!is.na(tenure_low),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- full_df %>% filter(loc_remote==T,!is.na(tenure_low),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- full_df %>% filter(loc_remote==F,!is.na(tenure_low),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite_low <- full_df %>% filter(!is.na(tenure_low),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==1) %>% pull(pct_2day_call_back) %>% mean()
drr2_avg_mu_pre_onsite_high <- full_df %>% filter(!is.na(tenure_low),!is.na(drr2_avg), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==0) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- full_df %>% filter(!is.na(tenure_low), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- full_df %>% filter(loc_remote==T,!is.na(tenure_low), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- full_df %>% filter(loc_remote==F,!is.na(tenure_low), !is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite_low <- full_df %>% filter(!is.na(tenure_low),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==1) %>% pull(drr2_success_per_hour) %>% mean()
call_success_mu_pre_onsite_high <- full_df %>% filter(!is.na(tenure_low),!is.na(drr2_success_per_hour), post_covid == 0 | dt >= as.Date("2020-04-06")) %>% filter(post_covid==0,onsite==1, tenure_low==0) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(pct_on_phone_tenure_low,
          complete_call_avg_duration_tenure_low,
          not_ready_tenure_low, 
          drr2_tenure_low, 
          csat_avg_tenure_low,
          call_success_tenure_low,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("\\% On Phone", "Min./Call", 
                             "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          column.labels = c("Decomposition", "Call Quality"),
          keep = paste0("^", c("post_covid:onsite:tenure_lowTRUE",
                               "post_covid:onsite:tenure_lowFALSE")),
          order = paste0("^", c("post_covid:onsite:tenure_lowTRUE",
                                "post_covid:onsite:tenure_lowFALSE")),
          covariate.labels = c("Low Tenure x Initially On-Site x Post", 
                               "High Tenure x Initially On-Site x Post"),
          add.lines = list( c("Pre Mean On-Site, Low Tenure", sprintf("%2.1f",
                                                                      c(pct_on_phone_mu_pre_onsite_low,
                                                                        complete_call_avg_duration_mu_pre_onsite_low,
                                                                        not_ready_per_call_mu_pre_onsite_low,
                                                                        drr2_avg_mu_pre_onsite_low,csat_avg_mu_pre_onsite_low,
                                                                        call_success_mu_pre_onsite_low))),
                            c("Pre Mean On-Site, High Tenure", sprintf("%2.1f",
                                                                       c(pct_on_phone_mu_pre_onsite_high,
                                                                         complete_call_avg_duration_mu_pre_onsite_high,
                                                                         not_ready_per_call_mu_pre_onsite_high,
                                                                         drr2_avg_mu_pre_onsite_high,csat_avg_mu_pre_onsite_high,
                                                                         call_success_mu_pre_onsite_high))),
                            c("", "", "", ""),
                            c("\\underline{Percentage Effects}", "", "", ""),
                            c("Low Tenure x Initially On-Site x Post", 
                              paste0("",round(100*coef(pct_on_phone_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/pct_on_phone_mu_pre_onsite_low, 1), "\\%"),
                              paste0("",round(100*coef(complete_call_avg_duration_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/complete_call_avg_duration_mu_pre_onsite_low, 1), "\\%"),
                              paste0("",round(100*coef(not_ready_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/not_ready_per_call_mu_pre_onsite_low, 1), "\\%"),
                              paste0("",round(100*coef(drr2_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/drr2_avg_mu_pre_onsite_low, 1), "\\%"),
                              paste0("",round(100*coef(csat_avg_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/csat_avg_mu_pre_onsite_low, 2), "\\%"),
                              paste0("",round(100*coef(call_success_tenure_low)["post_covid:onsite:tenure_lowTRUE"]/call_success_mu_pre_onsite_low, 2), "\\%")),
                            c("", 
                              sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/pct_on_phone_mu_pre_onsite_low, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/complete_call_avg_duration_mu_pre_onsite_low, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(not_ready_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/not_ready_per_call_mu_pre_onsite_low, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(drr2_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/drr2_avg_mu_pre_onsite_low, 1)),
                              sprintf("(%2.2f)",round(100*coef(summary(csat_avg_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/csat_avg_mu_pre_onsite_low, 1)),
                              sprintf("(%2.2f)",round(100*coef(summary(call_success_tenure_low))["post_covid:onsite:tenure_lowTRUE",2]/call_success_mu_pre_onsite_low, 1))),
                            c("High Tenure x Initially On-Site x Post", 
                              paste0("",round(100*coef(pct_on_phone_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/pct_on_phone_mu_pre_onsite_high, 1), "\\%"),
                              paste0("",round(100*coef(complete_call_avg_duration_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/complete_call_avg_duration_mu_pre_onsite_high, 1), "\\%"),
                              paste0("",round(100*coef(not_ready_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/not_ready_per_call_mu_pre_onsite_high, 1), "\\%"),
                              paste0("",round(100*coef(drr2_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/drr2_avg_mu_pre_onsite_high, 1), "\\%"),
                              paste0("",round(100*coef(csat_avg_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/csat_avg_mu_pre_onsite_high, 2), "\\%"),
                              paste0("",round(100*coef(call_success_tenure_low)["post_covid:onsite:tenure_lowFALSE"]/call_success_mu_pre_onsite_high, 2), "\\%")),
                            c("", 
                              sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/pct_on_phone_mu_pre_onsite_high, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/complete_call_avg_duration_mu_pre_onsite_high, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(not_ready_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/not_ready_per_call_mu_pre_onsite_high, 1)),
                              sprintf("(%2.1f)",round(100*coef(summary(drr2_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/drr2_avg_mu_pre_onsite_high, 1)),
                              sprintf("(%2.2f)",round(100*coef(summary(csat_avg_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/csat_avg_mu_pre_onsite_high, 1)),
                              sprintf("(%2.2f)",round(100*coef(summary(call_success_tenure_low))["post_covid:onsite:tenure_lowFALSE",2]/call_success_mu_pre_onsite_high, 1))),
                            c("", "", "", ""),
                            c("", " ", " ", " ", " ", " ", " "),
                            #c("Low Tenure x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            #c("Worker FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            #c("Age x Gender x Post FE", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                            c("Preferred Controls", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark","\\checkmark", "\\checkmark"),
                            c("", " ", " ", " ", " ", " ", " "),
                            c("\\# Workers", 
                              format(c(pct_on_phone_N_workers,
                                       pct_on_phone_N_workers,
                                       not_ready_per_call_N_workers,
                                       drr2_avg_N_workers,
                                       csat_avg_N_workers,
                                       call_success_N_workers), big.mark = ",")),
                            c("\\# Initially On-site", 
                              format(c(pct_on_phone_N_onsite_workers,
                                       pct_on_phone_N_onsite_workers,
                                       not_ready_per_call_N_onsite_workers,
                                       drr2_avg_N_onsite_workers,
                                       csat_avg_N_onsite_workers,
                                       call_success_N_onsite_workers), big.mark = ",")),
                            c("\\# Already Remote",format(c(pct_on_phone_N_remote_workers,
                                                            pct_on_phone_N_remote_workers,
                                                            not_ready_per_call_N_remote_workers,
                                                            drr2_avg_N_remote_workers,
                                                            csat_avg_N_remote_workers,
                                                            call_success_N_remote_workers), big.mark = ",")),
                            c("\\# Worker Days", 
                              format(pct_on_phone_tenure_low$N, big.mark = ","),
                              format(pct_on_phone_tenure_low$N, big.mark = ","),
                              format(not_ready_tenure_low$N, big.mark = ","),
                              format(drr2_tenure_low$N, big.mark = ","),
                              format(csat_avg_tenure_low$N, big.mark = ","),
                              format(call_success_tenure_low$N, big.mark = ","))),
          table.layout ="-t-sa-",
          float = F,
          out = file.path(output.path, "covid_did_donut_aux_measures_tenure_stacked.tex"))


file <- read_file(file = file.path(output.path,"covid_did_donut_aux_measures_tenure_stacked.tex"))
write_file(str_replace(file, "Low Tenure","& {\\\\color{white}{\\\\% On}} & {\\\\color{white}{\\\\underline{Min.}}}  & {\\\\color{white}{\\\\underline{Hold Min.}}} & {\\\\color{white}{\\\\% Call Back}} & {\\\\color{white}{Satisfaction}} & {\\\\color{white}{\\\\underline{Call Without Call Back}}} \\\\\\\\ \\\\vspace{-7mm} & {\\\\color{white}{Phone}} & {\\\\color{white}{Call}}  & {\\\\color{white}{Call}} & {\\\\color{white}{(2 Day)}} & {\\\\color{white}{Rating}} & {\\\\color{white}{Hour}} \\\\\\\\Low Tenure"),
           file = file.path(output.path,"covid_did_donut_aux_measures_tenure_stacked.tex"))

#### .------------------------------------------------------------------- ######
#### Table 4: Pre-Covid Event Study Design ####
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
es_calls <- felm(completed_calls_per_sch_hr ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee, call_type,dt,time_zone)   | 0 | id_employee, 
                 weight = es_full$weight,
                 data = es_full)
summary(es_calls)
es_pct_on_phone <- felm(pct_on_phone ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                        weight = es_full$weight,
                        data = es_full)
summary(es_pct_on_phone)
es_call_duration <- felm(complete_call_avg_duration ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                         weight = es_full$weight,
                         data = es_full)
summary(es_call_duration)
es_csat <- felm(csat_avg ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                weight = es_full$weight,
                data = es_full)
summary(es_csat)
es_drr2 <- felm(pct_2day_call_back ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                weight = es_full$weight,
                data = es_full)
summary(es_drr2)
es_hold <- felm(not_ready_per_call ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                weight = es_full$weight,
                data = es_full)
summary(es_hold)
es_success <- felm(drr2_success_per_hour ~ loc_remote  | paste(switcher_id_employee,id_employee) + paste(switcher_id_employee,call_type,dt,time_zone)   | 0 | id_employee, 
                   weight = es_full$weight,
                   data = es_full)
summary(es_success)

calls_N_workers <- es_full %>% filter(!is.na(completed_calls_per_sch_hr)) %>% pull(id_employee) %>% n_distinct()
calls_N_onsite_workers <- es_full %>% filter(!is.na(completed_calls_per_sch_hr)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
calls_N_remote_workers <- es_full %>% filter(!is.na(completed_calls_per_sch_hr)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
calls_mu_pre_onsite <- es_full %>% filter(!is.na(completed_calls_per_sch_hr)) %>% filter(loc_remote==F,switcher==T) %>% pull(completed_calls_per_sch_hr) %>% mean()

pct_on_phone_N_workers <- es_full %>% filter(!is.na(pct_on_phone)) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_onsite_workers <- es_full %>% filter(!is.na(pct_on_phone)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_remote_workers <- es_full %>% filter(!is.na(pct_on_phone)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_mu_pre_onsite <- es_full %>% filter(!is.na(pct_on_phone)) %>% filter(loc_remote==F,switcher==T) %>% pull(pct_on_phone) %>% mean()

complete_call_avg_duration_N_workers <- es_full %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration)) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_onsite_workers <- es_full %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_remote_workers <- es_full %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_mu_pre_onsite <- es_full %>% filter(!is.na(pct_on_phone),!is.na(complete_call_avg_duration)) %>% filter(loc_remote==F,switcher==T) %>% pull(complete_call_avg_duration) %>% mean()

csat_avg_N_workers <- es_full %>% filter(!is.na(csat_avg)) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- es_full %>% filter(!is.na(csat_avg)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- es_full %>% filter(!is.na(csat_avg)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- es_full %>% filter(!is.na(csat_avg)) %>% filter(loc_remote==F,switcher==T) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- es_full %>% filter(!is.na(not_ready_per_call)) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- es_full %>% filter(!is.na(not_ready_per_call)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- es_full %>% filter(!is.na(not_ready_per_call)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- es_full %>% filter(!is.na(not_ready_per_call)) %>% filter(loc_remote==F,switcher==T) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- es_full %>% filter(!is.na(drr2_avg)) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- es_full %>% filter(!is.na(drr2_avg)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- es_full %>% filter(!is.na(drr2_avg)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- es_full %>% filter(!is.na(drr2_avg)) %>% filter(loc_remote==F,switcher==T) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- es_full %>% filter(!is.na(drr2_success_per_hour)) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- es_full %>% filter(!is.na(drr2_success_per_hour)) %>% filter(switcher==F) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- es_full %>% filter(!is.na(drr2_success_per_hour)) %>% filter(switcher==T) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- es_full %>% filter(!is.na(drr2_success_per_hour)) %>% filter(loc_remote==F,switcher==T) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(es_calls, es_pct_on_phone, es_call_duration, es_hold, es_drr2,es_csat,
          es_success,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("Calls/Hour", "\\% On Phone", "Min./Call", 
                             "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction", 
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Remote"),
          column.labels = c("", "Decomposition", "Call Quality"),
          column.separate = c(1, 2,3),
          add.lines = list(c("Pre Mean for Switchers", sprintf("%2.1f",
                                                               c(calls_mu_pre_onsite,
                                                                 pct_on_phone_mu_pre_onsite,
                                                                 complete_call_avg_duration_mu_pre_onsite,
                                                                 not_ready_per_call_mu_pre_onsite,
                                                                 drr2_avg_mu_pre_onsite,
                                                                 csat_avg_mu_pre_onsite,
                                                                 call_success_mu_pre_onsite))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Remote in \\%", 
                             paste0("",round(100*coef(es_calls)["loc_remoteTRUE"]/calls_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(es_pct_on_phone)["loc_remoteTRUE"]/pct_on_phone_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(es_call_duration)["loc_remoteTRUE"]/complete_call_avg_duration_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(es_hold)["loc_remoteTRUE"]/not_ready_per_call_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(es_drr2)["loc_remoteTRUE"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(es_csat)["loc_remoteTRUE"]/csat_avg_mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(es_success)["loc_remoteTRUE"]/call_success_mu_pre_onsite, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(es_calls))["loc_remoteTRUE",2]/calls_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(es_pct_on_phone))["loc_remoteTRUE",2]/pct_on_phone_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(es_call_duration))["loc_remoteTRUE",2]/complete_call_avg_duration_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(es_hold))["loc_remoteTRUE",2]/not_ready_per_call_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(es_drr2))["loc_remoteTRUE",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(es_csat))["loc_remoteTRUE",2]/csat_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(es_success))["loc_remoteTRUE",2]/call_success_mu_pre_onsite, 1))),
                           c("", "", "", "", ""),
                           c("Worker Fixed Effects", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c("Call-Queue Fixed Effects", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(calls_N_workers,
                                      pct_on_phone_N_workers,
                                      pct_on_phone_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers,
                                      call_success_N_workers), big.mark = ",")),
                           c("\\# Switch to Remote", 
                             format(c(calls_N_remote_workers,
                                      pct_on_phone_N_remote_workers,
                                      pct_on_phone_N_remote_workers,
                                      not_ready_per_call_N_remote_workers,
                                      drr2_avg_N_remote_workers,
                                      csat_avg_N_remote_workers,
                                      call_success_N_remote_workers), big.mark = ",")),
                           c("\\# Stay On-Site",format(c(calls_N_onsite_workers,
                                                         pct_on_phone_N_onsite_workers,
                                                         pct_on_phone_N_onsite_workers,
                                                         not_ready_per_call_N_onsite_workers,
                                                         drr2_avg_N_onsite_workers,
                                                         csat_avg_N_onsite_workers,
                                                         call_success_N_onsite_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(sum(es_calls$weights), big.mark = ","),
                             format(sum(es_pct_on_phone$weights), big.mark = ","),
                             format(sum(es_pct_on_phone$weights), big.mark = ","),
                             format(sum(es_hold$weights), big.mark = ","),
                             format(sum(es_drr2$weights), big.mark = ","),
                             format(sum(es_csat$weights), big.mark = ","),
                             format(sum(es_success$weights), big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "event_study_all_measures.tex"))

file <- read_file(file = file.path(output.path,"event_study_all_measures.tex"))
write_file(str_replace(file, "..Calls/Hour......On Phone...Min..Call...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "\\\\cline{3-4} \\\\cline{5-7} \\\\\\\\[-1.8ex] 
                       & \\\\underline{Calls} & \\\\% On & \\\\underline{Min.}  & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Hour & Phone & Call  & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"event_study_all_measures.tex"))




#### .------------------------------------------------------------------- ######
####  Table 5: Selection ####
df_selection_covid <- full_df %>%
  filter(dt >= as.Date("2020-04-06")) 

raw <- felm(calls_per_working_hr ~ remote | 0 | 0 | id_employee, data = df_selection_covid)
dem <- felm(calls_per_working_hr ~ remote  | paste(female,round(age)) | 0 | id_employee, data = df_selection_covid)
queue <- felm(calls_per_working_hr ~ remote  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_covid <- felm(calls_per_working_hr ~ remote  +  covid_cases_per_10k  |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)
queue_pay <- felm(calls_per_working_hr ~ remote  + covid_cases_per_10k  + entry_pay_at_location |   paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid  %>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_pay_oo <- felm(calls_per_working_hr ~ remote  +  covid_cases_per_10k+  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage + msa_unemployment_rate |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid%>% mutate(entry_pay_at_location = ifelse(entry_pay_at_location>14, 16, entry_pay_at_location)))
queue_caregiver <- felm(calls_per_working_hr ~ remote + covid_cases_per_10k  + d_mother + d_father  +  entry_pay_at_location  + msa_csr_oo_mu_hourly_wage + msa_unemployment_rate |  paste(female,round(age)) + paste(dt,time_zone,call_type) | 0 | id_employee, data = df_selection_covid)

N_workers <- df_selection_covid %>% pull(id_employee) %>% n_distinct()
N_onsite_workers <- df_selection_covid %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
N_remote_workers <- df_selection_covid %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
N_workers_ch <- df_selection_covid %>%   filter(!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_onsite_workers_ch <- df_selection_covid %>% filter(onsite==1,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
N_remote_workers_ch <- df_selection_covid %>%  filter(onsite==0,!is.na(child_caregiver)) %>% pull(id_employee) %>% n_distinct()
mu_onsite <- full_df %>% filter(onsite==1, post_covid==0) %>% pull(calls_per_working_hr) %>% mean()
mu_onsite_ch <- full_df %>%  filter(onsite==1, post_covid==0,!is.na(child_caregiver)) %>% pull(calls_per_working_hr) %>% mean()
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
          dep.var.labels = c("Calls per Hour"),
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
                           c("Age x Gender FE", "", "$\\checkmark$", "$\\checkmark$",  "$\\checkmark$", "$\\checkmark$", "$\\checkmark$", "$\\checkmark$"),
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
          out = file.path(output.path, "covid_selection.tex"))

#### .------------------------------------------------------------------- ######
#### Table 6: Selection Quality ####
df_selection_covid <- full_df %>%
  filter(dt >= as.Date("2020-04-06")) 

calls <- felm(calls_per_working_hr ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid %>% filter(!is.na(pct_on_phone)))
pct_on_phone <- felm(pct_on_phone ~ remote |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
complete_call_avg_duration <- felm(complete_call_avg_duration ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
pct_handled <- felm(pct_handled ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
csat_avg <- felm(csat_avg ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
not_ready_per_call <- felm(not_ready_per_call ~ remote  | paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
drr2_avg <- felm(pct_2day_call_back ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)
call_success <- felm(drr2_success_per_hour ~ remote  |  paste(post_covid,female,age) + paste(dt, time_zone, call_type) | 0 | id_employee, data =df_selection_covid)

pct_on_phone_N_workers <- df_selection_covid %>% filter(!is.na(pct_on_phone)) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_onsite_workers <- df_selection_covid %>% filter(!is.na(pct_on_phone)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_N_remote_workers <- df_selection_covid %>% filter(!is.na(pct_on_phone)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
pct_on_phone_mu_pre_onsite <- full_df %>% filter(!is.na(pct_on_phone)) %>% filter(post_covid==0,onsite==1) %>% pull(pct_on_phone) %>% mean()

complete_call_avg_duration_N_workers <- df_selection_covid %>% filter(!is.na(complete_call_avg_duration)) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_onsite_workers <- df_selection_covid %>% filter(!is.na(complete_call_avg_duration)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_N_remote_workers <- df_selection_covid %>% filter(!is.na(complete_call_avg_duration)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
complete_call_avg_duration_mu_pre_onsite <- full_df %>% filter(!is.na(complete_call_avg_duration)) %>% filter(post_covid==0,onsite==1) %>% pull(complete_call_avg_duration) %>% mean()

csat_avg_N_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_onsite_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
csat_avg_N_remote_workers <- df_selection_covid %>% filter(!is.na(csat_avg)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
csat_avg_mu_pre_onsite <- full_df %>% filter(!is.na(csat_avg)) %>% filter(post_covid==0,onsite==1) %>% pull(csat_avg) %>% mean()

not_ready_per_call_N_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_onsite_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_N_remote_workers <- df_selection_covid %>% filter(!is.na(not_ready_per_call)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
not_ready_per_call_mu_pre_onsite <- full_df %>% filter(!is.na(not_ready_per_call)) %>% filter(post_covid==0,onsite==1) %>% pull(not_ready_per_call) %>% mean()

drr2_avg_N_workers <- df_selection_covid %>% filter(!is.na(drr2_avg)) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_onsite_workers <- df_selection_covid %>% filter(!is.na(drr2_avg)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
drr2_avg_N_remote_workers <- df_selection_covid %>% filter(!is.na(drr2_avg)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
drr2_avg_mu_pre_onsite <- full_df %>% filter(!is.na(drr2_avg)) %>% filter(post_covid==0,onsite==1) %>% pull(pct_2day_call_back) %>% mean()

call_success_N_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% pull(id_employee) %>% n_distinct()
call_success_N_onsite_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% filter(onsite==1) %>% pull(id_employee) %>% n_distinct()
call_success_N_remote_workers <- df_selection_covid %>% filter(!is.na(drr2_success_per_hour)) %>% filter(onsite==0) %>% pull(id_employee) %>% n_distinct()
call_success_mu_pre_onsite <- full_df %>% filter(!is.na(drr2_success_per_hour)) %>% filter(post_covid==0,onsite==1) %>% pull(drr2_success_per_hour) %>% mean()

stargazer(pct_on_phone,
          complete_call_avg_duration,
          not_ready_per_call,
          drr2_avg,
          csat_avg,
          call_success,
          type = "latex",
          digits=2,
          omit.stat = c("adj.rsq", "ser", "N",  "F"),
          dep.var.labels = c("\\% On Phone", "Min./Call", 
                             "Hold Min./Call", "\\% Call Back in 2 Days", "Satisfaction",
                             "Call Without Call Back/Hour"),
          covariate.labels = c("Initially Remote"),
          column.labels = c("Decomposition", "Call Quality"),
          column.separate = c(2,3),
          keep =  paste0("^", c("remote"),"$"),
          order = paste0("^", c("remote"), "$"),
          add.lines = list(c("Pre Mean On-Site", sprintf("%2.1f",
                                                         c(pct_on_phone_mu_pre_onsite,
                                                           complete_call_avg_duration_mu_pre_onsite,
                                                           not_ready_per_call_mu_pre_onsite,
                                                           drr2_avg_mu_pre_onsite,csat_avg_mu_pre_onsite,
                                                           call_success_mu_pre_onsite))),
                           c("", " ", " ", " ", " ", " ", " "),
                           c("Initially Remote in \\%", 
                             paste0("",round(100*coef(pct_on_phone)["remote"]/pct_on_phone_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(complete_call_avg_duration)["remote"]/complete_call_avg_duration_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(not_ready_per_call)["remote"]/not_ready_per_call_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(drr2_avg)["remote"]/drr2_avg_mu_pre_onsite, 1), "\\%"),
                             paste0("",round(100*coef(csat_avg)["remote"]/csat_avg_mu_pre_onsite, 2), "\\%"),
                             paste0("",round(100*coef(call_success)["remote"]/call_success_mu_pre_onsite, 1), "\\%")),
                           c("", 
                             sprintf("(%2.1f)",round(100*coef(summary(pct_on_phone))["remote",2]/pct_on_phone_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(complete_call_avg_duration))["remote",2]/complete_call_avg_duration_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(not_ready_per_call))["remote",2]/not_ready_per_call_mu_pre_onsite, 1)),
                             sprintf("(%2.1f)",round(100*coef(summary(drr2_avg))["remote",2]/drr2_avg_mu_pre_onsite, 1)),
                             sprintf("(%2.2f)",round(100*coef(summary(csat_avg))["remote",2]/csat_avg_mu_pre_onsite, 2)),
                             sprintf("(%2.2f)",round(100*coef(summary(call_success))["remote",2]/call_success_mu_pre_onsite, 1))),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("Preferred Controls", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark", "\\checkmark"),
                           c(" ", " ", " ", " ", " ", " ", " "),
                           c("\\# Workers", 
                             format(c(pct_on_phone_N_workers,
                                      complete_call_avg_duration_N_workers,
                                      not_ready_per_call_N_workers,
                                      drr2_avg_N_workers,
                                      csat_avg_N_workers, call_success_N_workers), big.mark = ",")),
                           c("\\# Initially On-site", 
                             format(c(pct_on_phone_N_onsite_workers,
                                      complete_call_avg_duration_N_onsite_workers,
                                      not_ready_per_call_N_onsite_workers,
                                      drr2_avg_N_onsite_workers,
                                      csat_avg_N_onsite_workers, call_success_N_onsite_workers), big.mark = ",")),
                           c("\\# Initially Remote",format(c(pct_on_phone_N_remote_workers,
                                                             complete_call_avg_duration_N_remote_workers,
                                                             not_ready_per_call_N_remote_workers,
                                                             drr2_avg_N_remote_workers,
                                                             csat_avg_N_remote_workers, call_success_N_remote_workers), big.mark = ",")),
                           c("\\# Worker Days", 
                             format(pct_on_phone$N, big.mark = ","),
                             format(complete_call_avg_duration$N, big.mark = ","),
                             format(not_ready_per_call$N, big.mark = ","),
                             format(drr2_avg$N, big.mark = ","),
                             format(csat_avg$N, big.mark = ","),
                             format(call_success$N, big.mark = ",")),
                           c("", "", "", "")),
          table.layout ="-cd#-t-as-",
          float = F,
          out = file.path(output.path, "covid_selection_aux_measures.tex"))

file <- read_file(file = file.path(output.path,"covid_selection_aux_measures.tex"))
write_file(str_replace(file, "....\\% On Phone...Min..Call...Hold Min..Call......Call Back in 2 Days...Satisfaction...Call Without Call Back/Hour",
                       "\\\\cline{2-3} \\\\cline{4-6} \\\\\\\\[-1.8ex] 
                       & \\\\% On & \\\\underline{Min.}  & \\\\underline{Hold Min.} & \\\\% Call Back & Satisfaction & \\\\underline{Call Without Call Back} \\\\\\\\
                       & Phone & Call  & Call & (2 Day) & Rating & Hour"),
           file = file.path(output.path,"covid_selection_aux_measures.tex"))

