#### ----------------------- Read in Data -------------------------------------- ######
#### ... ACS ####
ddi <- read_ipums_ddi(file.path(data.path, "background/acs/usa_00061.xml"))
acs <- read_ipums_micro(ddi)  %>%
  clean_names() %>%
  mutate(telework = ifelse(tranwork==80, 1, ifelse(tranwork==0, NA, 0)))

acs <- acs %>%
  mutate(id = paste(cbserial, pernum),
         serial = serial,
         pernum = pernum,
         doiy = year,
         wgt = perwt,
         emp_lw = ifelse(as_factor(empstat) == "Employed", 1, 0),
         female = ifelse(sex==2, "Female", "Male"),
         edlevel = factor(case_when(educd >= 101 ~ "College +", 
                                    educd >= 65 ~ "Some college",
                                    educd >= 62 ~ "HS grad",
                                    educd > 1 ~ "Below HS"),
                          levels= c("Below HS", "HS grad", "Some college", "College +")),
         college =ifelse(edlevel == "College +", 1, 0),
         hsandbelow =ifelse(edlevel %in% c("<HS", "HS grad"), 1, 0),
         edlevel_plus = factor(case_when(educd >= 114 ~ ">College", 
                                         educd >= 101 ~ "College",
                                         educd >= 65 ~ "Some\ncollege",
                                         educd > 1 ~ "No\ncollege"),
                               levels= c("No\ncollege", "Some\ncollege", "College", ">College"))) 


####... Pulse Surveys ####
pulse <- NULL
for(i_survey in c(34:54)) {
  if(i_survey <= 40) {
    survey <- read_csv(file.path(data.path, sprintf("background/household_pulse/HPS_Week%d_PUF_CSV/pulse2021_puf_%d.csv",
                                                    i_survey, i_survey))) 
  } else if(i_survey <= 52 ) {
    survey <- read_csv(file.path(data.path, sprintf("background/household_pulse/HPS_Week%d_PUF_CSV/pulse2022_puf_%d.csv",
                                                    i_survey, i_survey))) 
  } else {
    survey <- read_csv(file.path(data.path, sprintf("background/household_pulse/HPS_Week%d_PUF_CSV/pulse2023_puf_%d.csv",
                                                    i_survey, i_survey))) 
  }
  pulse <- bind_rows(pulse, survey)
}

pulse <- pulse %>%
  clean_names()

pulse <- pulse %>%
  mutate(college = ifelse(eeduc >= 6, 1, 0),
         worked_onsite = case_when(activity1 %in% c(1, 2) ~ ifelse(activity1 == 1, 1, 0)),
         worked_remotely = case_when(activity2 %in% c(1, 2) ~ ifelse(activity2 == 1, 1, 0)),
         indoor_shopping = case_when(activity3 %in% c(1, 2) ~ ifelse(activity3 == 1, 1, 0)),
         indoor_eating = case_when(activity4 %in% c(1, 2) ~ ifelse(activity4 == 1, 1, 0)),
         indoor_medical = case_when(activity5 %in% c(1, 2) ~ ifelse(activity5 == 1, 1, 0)),
         survey = as.Date(as.character(factor(week, levels = c(34:54),
                                              labels = c(as.Date("2021-07-21"),as.Date("2021-08-04"),
                                                         as.Date("2021-08-18"),as.Date("2021-09-01"),
                                                         as.Date("2021-09-15"),as.Date("2021-09-29"),
                                                         as.Date("2021-12-01"),as.Date("2021-12-29"),
                                                         as.Date("2022-01-26"),as.Date("2022-03-02"),
                                                         as.Date("2022-03-30"),as.Date("2022-04-27"),
                                                         as.Date("2022-06-01"),as.Date("2022-06-29"),
                                                         as.Date("2022-07-27"), as.Date("2022-09-14"),
                                                         as.Date("2022-10-05"),as.Date("2022-11-02"),
                                                         as.Date("2022-12-09"), as.Date("2023-01-04"),as.Date("2023-02-01"))))),
         year = year(survey),
         age = year - tbirth_year) %>%
  mutate(sh_in_the_office = case_when(worked_remotely==0 ~ 1,
                                      worked_onsite==0 ~ 0,
                                      worked_onsite==1 & worked_remotely==1 ~ 1/2))
pulse <- pulse %>%
  mutate(sh_in_the_office = case_when(worked_remotely==0 ~ 1,
                                      worked_onsite==0 ~ 0,
                                      worked_onsite==1 & worked_remotely==1 ~ 1/2),
         sh_in_the_office = case_when(!is.na(sh_in_the_office) ~ sh_in_the_office,
                                      anywork==1 ~
                                        case_when(twdays==4 ~ 1,
                                                  twdays_resp == 4 ~1,
                                                  twdays_resp == 1 ~ 0.7,
                                                  twdays_resp ==2 ~ .3,
                                                  twdays == 3 ~ 0,
                                                  twdays == 1 ~ 0.7,
                                                  twdays ==2 ~ .3,
                                                  twdays == 3 ~ 0)))



table(pulse$twdays)
table(pulse$twdays, pulse$twdays_resp)
table(pulse$twdays_resp)
pulse %>% filter(anywork==1) %>%
  summarise(weighted.mean(sh_in_the_office, w = pweight, na.rm=T))

table(pulse$sh_in_the_office, pulse$twdays_resp, pulse$year)

# We assign 30% of days worked from
# home at the individual level if the
# response to the HHP working from home
# question was “Yes, for 1-2 days;” we
# assign 70% if they said “Yes, for 3-4
# days;” 100% if they said “Yes, for 5 or
# more days;” and 0 for “No.”
table(pulse$twdays_resp, pulse$worked_remotely)


#### ... Survey of Work Arrangements and Attitudes ####
wfh_survey <- read_csv(file.path(data.path, "background/swaa/WFHdata_November23.csv"))

wfh_survey <- wfh_survey %>%
  mutate(id = row_number())

wfh_survey <- wfh_survey %>%
  mutate(dt_str = paste((str_extract(date, "20[0-9][0-9]")),
                        str_pad(str_extract(date, "[0-9]?[0-9]$"),2, pad="0", side = "left"),
                        "01", sep = "-"))
wfh_survey <- wfh_survey %>%
  mutate(dt = as.Date(dt_str,format = "%Y-%m-%d")) %>%
  select(-dt_str)

wfh_survey <- wfh_survey %>%
  mutate(wfhcovid_fracmat_hatfull = case_when(!is.na(wfhcovid_fracmat) ~ wfhcovid_fracmat,
                                              dt >= as.Date("2020-11-01") & dt < as.Date("2021-11-01") ~ wfhcovid_frac))


wfh_survey <- wfh_survey %>%
  mutate(year = as.numeric(str_extract(date, "20[0-9][0-9]"))) %>%
  mutate(wfh_days_postCOVID_ss = factor(wfh_days_postCOVID_ss, levels = c(1,2,3,4,5,6),
                                        labels = c("Rarely or never", "1 day per week",
                                                   "2 days per week", "3 days per week", "4 days per week",
                                                   "5 days per week")),
         wfh_days_postCOVID_ss_cat = factor(case_when(wfh_days_postCOVID_ss == "Rarely or never" ~ "Fully\nOn-site",
                                                      wfh_days_postCOVID_ss == "5 days per week" ~ "Fully\nRemote",
                                                      T ~ "Hybrid"), levels = c("Fully\nOn-site", "Hybrid", "Fully\nRemote")))


wfh_survey %>% filter(occupation==5) %>% summarise(mean(wfh_expect, na.rm=T))

#### ... ATUS ####
ddi <- read_ipums_ddi(file.path(data.path, "background/atus/atus_00013.xml"))
data_atus <- read_ipums_micro(ddi)

data_atus <- data_atus %>%
  clean_names()

names(data_atus)

cps_info <- data_atus %>%
  filter(!is.na(pernum)) %>%
  select(-rectype, -region, -statefip, -metro, -msasize, -metarea, -county, -ageychild,
         -actline, -activity, -where, -duration, -duration_ext, -starts_with("sc"), -meaning, -wholine, -starts_with("relate"),
         -agew, -sexw, -starts_with("lineno"), -hh_ec, -relater, -ecage, -ecyear, -ecmonth, -actlinew, -interact,
         -start, -stop,-sec_all_ln) %>%
  left_join(data_atus %>%
              filter(!is.na(region)) %>%
              select(caseid, region, statefip, metro, msasize, metarea, county, ageychild),
            by = c("caseid"))
names(cps_info)
table(cps_info$region)


atus_names <- c("caseid", 
                names(data_atus)[!(names(data_atus) %in% c(names(cps_info), "linenor", "hh_ec", "relater","ecage", "ecyear", "ecmonth",
                                                           c("actlinew", "linenow", "wholine", "relatew", "relatewu", "agew", "sexw") ))])

atus_names
nrow(data_atus %>% select(actline) %>% filter(!is.na(actline)))
atus <- data_atus %>% 
  filter(!is.na(actline)) %>%
  select_at(atus_names) 
nrow(atus)

atus <- atus %>%
  mutate(f_activity = as_factor(activity),
         f_where = as_factor(where),
         working = ifelse(str_detect(f_activity, "Work\\,"), 1, 0),
         at_home = ifelse(str_detect(f_where, "home"), 1, 0),
         hrs_work = working*duration/60,
         hrs_work_from_home = at_home*working*duration/60,
         hrs_commute = ifelse(f_activity=="Travel related to working", duration/60, 0)) 

r_atus <- atus %>% 
  group_by(caseid) %>%
  summarise(hrs_work = sum(hrs_work, na.rm = T),
            hrs_work_from_home = sum(hrs_work_from_home, na.rm = T)) %>%
  ungroup() %>%
  mutate(sh_at_home = 100*hrs_work_from_home/hrs_work)

nrow(r_atus)
r_atus <- r_atus %>%
  left_join(cps_info, by = "caseid") %>%
  mutate(gender = factor(sex, levels = c(1,2), labels = c("Male", "Female")))
nrow(r_atus)
table(is.na(r_atus$cpsidp))

table(r_atus$month, r_atus$hrs_work>0)
table(r_atus$day, r_atus$hrs_work>0)
summary(r_atus$hrs_work_from_home)

table(r_atus$day)
  


#### ... CPS ####
ddi <- read_ipums_ddi(file.path(data.path, "background/cps/cps_00030.xml"))
cps_data <- read_ipums_micro(ddi) %>%
  rename_with(tolower)

table(cps_data$year)

cps_data <- cps_data %>%
  mutate(id = paste(year, serial, pernum))

cps_data <- cps_data %>%
  select(-ends_with("occ_name"), -ends_with("ly_name"),  -ends_with("occ10_name")) %>%
  mutate(year_range  = case_when(year <= 2002 ~ "1990-2002",
                                 year <= 2010 ~ "2003-2010",
                                 year >= 2011 ~ "2011-2021")) %>%
  left_join(read_csv(file.path(data.path, "background/cps/occ_codes.csv")) %>%
              mutate(Code = as.numeric(Code)) %>%
              rename(occ = Code, occ_name = Label, year_range = `Year Range`), by = c("occ", "year_range")) %>%
  left_join(read_csv(file.path(data.path, "background/cps/occ_codes.csv")) %>%
              mutate(Code = as.numeric(Code)) %>%
              rename(occ2010 = Code, occ10_name = Label, year_range = `Year Range`), by = c("occ2010", "year_range")) %>%
  mutate(occ10_name = factor(occ10_name)) %>%
  mutate(occ_name = factor(occ_name)) %>%
  left_join(read_csv(file.path(data.path, "background/cps/occ_codes.csv")) %>%
              mutate(Code = as.numeric(Code)) %>%
              rename(occ10ly = Code, occ10ly_name = Label, year_range = `Year Range`), by = c("occ10ly", "year_range")) %>%
  mutate(occ10ly_name = factor(occ10ly_name)) %>%
  left_join(read_csv(file.path(data.path, "background/cps/occ_codes.csv")) %>%
              mutate(Code = as.numeric(Code)) %>%
              rename(jtocc = Code, jtocc_name = Label, year_range = `Year Range`), by = c("jtocc", "year_range")) %>%
  mutate(jtocc_name = factor(jtocc_name))  %>%
  left_join(read_csv(file.path(data.path, "background/cps/occ_codes.csv")) %>%
              mutate(Code = as.numeric(Code)) %>%
              rename(occly = Code, occly_name = Label, year_range = `Year Range`), by = c("occly", "year_range")) %>%
  mutate(occly_name = factor(occly_name)) 

cps_data <- cps_data %>%
  mutate(occ10ly_name = factor(ifelse(occ10ly == 9100, "Bus and Ambulance Drivers and Attendants", as.character(occ10ly_name))))

#### .------------------------------------------------------------- ######
#### Time Series Trends ####
bind_rows(acs %>% 
            filter(!is.na(year), occ2010 %in% c(4940, 5100, 5310, 5240)) %>%
            filter(age >= 18, age <= 64, uhrswork/5>= 7, year>=2003) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_in_the_office = 100-100*mean(telework, na.rm = T)) %>%
            ungroup() %>% mutate(source="American Community Survey"),
          pulse %>%
            filter(age>=18, age<=64, anywork==1, twdays>0, !is.na(twdays_resp)) %>%
            mutate(year = year + month(survey)/12,
                   exclude = year %in% c(2022+6/12,
                                         2022+7/12),
                   twdays_resp = ifelse(twdays_resp < 0, NA, twdays_resp)) %>%
            filter(!exclude) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_in_the_office = 100*weighted.mean(as_factor(twdays) %in% c(1,2,4) &
                                                             (is.na(twdays_resp) | (as_factor(twdays_resp) %in% c(1,2,4))), w = pweight, na.rm = T),
                      worked_remotely = weighted.mean(worked_remotely, w = pweight, na.rm = T)) %>%
            ungroup() %>%
            mutate(source = "Census Household Pulse Survey") ,
          wfh_survey %>%
            filter(age_quant>=18, age_quant<=64,
                   workhours_duringCOVID>=35, iincomebin>0) %>%
            mutate(high_remote=wfhcovid_frac>50,
                   education_s = ifelse(education_s>=4, "College+", "<College")) %>%
            mutate(year = (as.numeric(str_extract(date, "20[0-9][0-9]")) + floor(as.numeric(str_extract(date, "[0-9]?[0-9]$"))/2)*2/12)) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_in_the_office = 100-100*weighted.mean(wfhcovid_frac>90, w = cratio100, na.rm = T),
                      policy = 100*mean((wfh_days_postCOVID_boss_ss-1)==5, na.rm = T)) %>%
            ungroup() %>% mutate(source = "SWAA"),  
          r_atus %>% 
            mutate(year = (as.numeric(year) + floor(month/4)*4/12)) %>%
            filter(!is.na(year)) %>%
            filter(age >= 18, age <= 64, hrs_work>= 7) %>%
            filter(day!=1, day !=7) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_in_the_office = 100-100*mean(hrs_work_from_home==hrs_work, na.rm = T)) %>%
            ungroup() %>% filter(count>= 150) %>% mutate(source = "American Time Use Survey")) %>% 
  mutate(sh_remote = 100-sh_in_the_office) %>% 
  mutate(source = factor(source, levels = c("American Time Use Survey", "American Community Survey",
                                            "Census Household Pulse Survey", "SWAA"))) %>%
  ggplot(aes(x = year, y = 100-sh_in_the_office, color = source, shape = source))+ 
  geom_hline(yintercept = 0) + 
  geom_point(size = 2) + geom_line(size= 1.1) + g15c_style + 
  labs(x = "", y = "% Remote") + 
  theme(legend.title = element_blank(),
        axis.title.x = element_blank()) + guides(color=guide_legend(nrow=2,byrow=TRUE)) + ylim(0,50)
ggsave(file.path(output.path, "ts_atus_bloom_ft_all.pdf"), dpi = 300, width = 8.5, height = 4.5)

r_atus %>% 
  mutate(year = (as.numeric(year) + floor(month/4)*4/12)) %>%
  filter(!is.na(year)) %>%
  filter(age >= 18, age <= 64, hrs_work>= 7) %>%
  filter(day!=1, day !=7) %>%
  group_by(year) %>%
  summarise(count = n(), 
            sh_wfh = 100*mean(hrs_work_from_home==hrs_work, na.rm = T)) %>%
  ungroup() %>% filter(year == 2019) %>%
  filter(count>= 150) %>% mutate(source = "American Time Use Survey")

acs %>% 
  filter(!is.na(year), occ2010 %in% c(4940, 5100, 5310, 5240)) %>%
  filter(age >= 18, age <= 64, uhrswork/5>= 7, year>=2003) %>%
  group_by(year) %>%
  summarise(count = n(), 
            sh_all_remote = 100*mean(telework, na.rm = T)) %>%
  ungroup() %>% mutate(source="American Community Survey") %>%
  arrange(-year)

# Mas and Pallais definition = telemarketers = 4940, bill and account collectors = 5100,
# customer service representatives = 5240, and interviewers (except eligibility and loan) = 5310
bind_rows(acs %>% 
            filter(!is.na(year), occ2010 %in% c(4940, 5100, 5310, 5240)) %>%
            filter(age >= 18, age <= 64, uhrswork/5>= 7, year>=2003) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_all_remote = 100*mean(telework, na.rm = T)) %>%
            ungroup() %>% mutate(source="American Community Survey"),
          r_atus %>% 
            mutate(year = (as.numeric(year) + floor(month/6)*6/12),
                   year = ifelse(year < 2020 | year > 2020, floor(year), year)) %>%
            filter(!is.na(year), occ %in% c(4940, 5100, 5310, 5240)) %>%
            filter(age >= 18, age <= 64, hrs_work>= 7) %>%
            filter(day!=1, day !=7) %>%
            group_by(year) %>%
            summarise(count = n(), 
                      sh_all_remote = 100*mean(hrs_work_from_home==hrs_work, na.rm = T),
                      sh_any_in_office = 100 - 100*mean(hrs_work_from_home>0, na.rm = T),
                      sh_in_the_office = 100-100*mean(hrs_work_from_home/hrs_work, na.rm = T)) %>%
            ungroup() %>% filter(count>2) %>% mutate(source="American Time Use Survey")) %>%
  mutate(source = factor(source, levels = c("American Time Use Survey", "American Community Survey"))) %>% 
  ggplot(aes(x = year, y = sh_all_remote, color = source, shape = source)) + 
  geom_hline(yintercept = 0) + 
  geom_point(size = 2) + geom_line(size= 1.1) + g15c_style + 
  labs(x = "", y = "% Remote among Phone Workers") + 
  theme(legend.title = element_blank(),
        axis.title.x = element_blank()) 
ggsave(file.path(output.path,"ts_atus_bloom_phone_workers.pdf"), dpi = 300, width = 8.5, height = 4.5)



#### .------------------------------------------------------------- ######
#### Preference for Hybrid ####
bind_rows(wfh_survey %>% filter(occupation == 10) %>%
            group_by(wfh_days_postCOVID_ss_cat) %>%
            summarise(count=n()) %>%
            ungroup() %>%
            mutate(sh = 100*count/sum(count)) %>%
            mutate(type = "Service Occupations"), 
          wfh_survey %>%
            group_by(wfh_days_postCOVID_ss_cat) %>%
            summarise(count=n()) %>%
            ungroup() %>%
            mutate(sh = 100*count/sum(count)) %>%
            mutate(type = "All Occupations")) %>%
  ggplot(aes(x =wfh_days_postCOVID_ss_cat, y = sh, fill = type)) + 
  geom_bar(stat="identity", position = "dodge") + g15c_style + 
  labs(x = "Desired Work Arrangement", y = "% Respondents") + 
  scale_fill_manual(values = c("black", g15c_colors[1])) +
  facet_grid(. ~ type) + guides(fill="none") + ann_x + ann_y +
  geom_hline(yintercept = 0) + theme(legend.title = element_blank()) + ylim(0,50)
ggsave(file.path(output.path, "hist_desired_work_arrangements_by_occ.pdf"), width = 8, height = 6, dpi = 300)

#### .------------------------------------------------------------- ######
#### Variation in Preferences ####
wfh_survey %>%
  mutate(survey_month = as.Date(ifelse(str_detect(date, "[0-9][0-9]$"),
                                       sprintf("%s/%s/15", str_extract(date, "^[0-9][0-9][0-9][0-9]"),
                                               str_extract(date, "[0-9][0-9]$")),
                                       sprintf("%s/0%s/15", str_extract(date, "^[0-9][0-9][0-9][0-9]"),
                                               str_extract(date, "[0-9]$"))))) %>%
  filter(survey_month >= as.Date("2020-09-01")) %>%
  mutate(survey_month = round_date(survey_month, unit = "bimonth")) %>%
  group_by(survey_month) %>%
  summarise(n = n(),
            WTP = weighted.mean(wfh_feel_quant, w =  cratio100, na.rm = T),
            Q25 = quantile(wfh_feel_quant, 0.25, na.rm = T),
            WTPPos = weighted.mean(ifelse(wfh_feel_quant>0, wfh_feel_quant, NA), w =  cratio100, na.rm = T),
            WTPPos = weighted.mean(wfh_feel_quant>0, w =  cratio100, na.rm = T),
            WTP2 = sqrt(weighted.mean((wfh_feel_quant-WTP)^2, w =  cratio100, na.rm = T))) %>%
  ungroup() %>%
  filter(!is.na(WTP)) %>%
  mutate(survey_month = as.Date(survey_month)) %>% 
  ggplot(aes(x = survey_month, y = WTP2)) + 
  geom_point() + 
  geom_line() + 
  g15c_style + 
  scale_x_date(date_breaks = "2 month", date_labels =  "%b %Y")  + 
  labs(x = "Month", y = "Std. Dev. % Of Pay Willing to Give up For Hybrid") 
ggsave(file.path(output.path, "std_pref.pdf"), width = 8, height = 5.5, dpi = 300)

#### .------------------------------------------------------------- ######
#### Outside Options from CPS ####
#### ... Determine Transition Matrix ####
# The retailer may be hiring workers from other customer service jobs or from adjacent occupations.
# Thus, to characterize how easy it would be for the retailer to recruit productive call-center workers at its \$14/hour wage,
# we assess the frequency with which workers transitions from other occupations into customer service jobs nationally 
# and then characterize the local wages in those adjacent alternatives. This gives us an index of workers' outside
# options in related occupations to customer service. 
directional <- cps_data %>%
  filter(!is.na(asecwth)) %>%
  group_by(year) %>%
  mutate(weight = asecwth/sum(asecwth, na.rm = T)) %>%
  ungroup() %>%
  filter(occ10ly != 9999, occ2010 != 9999, occ2010 %in% c(5240) | 
           occ10ly %in% c(5240), year >=2018, year <= 2020) %>%
  mutate(other_occ_name = ifelse(occ10_name=="Customer service representatives",
                                 as.character(occ10ly_name), as.character(occ10_name))) %>%
  mutate(other_occ = ifelse(occ10_name=="Customer service representatives",
                            occ10ly, occ2010)) %>%
  mutate(transition_type = case_when(occ10_name=="Customer service representatives" & occ10ly_name == "Customer service representatives" ~ "No move",
                                     occ10ly_name=="Customer service representatives" ~ "Transition out of CSR",
                                     occ10_name=="Customer service representatives" ~ "Transition into CSR")) %>%
  filter(transition_type %in% c("Transition into CSR","No move")) %>%
  group_by(other_occ, other_occ_name) %>%
  summarise(csr_transition_sh=n(),
            csr_transition_sh_weighted = sum(weight)) %>%
  ungroup() %>%
  mutate(csr_transition_sh = csr_transition_sh/sum(csr_transition_sh),
         csr_transition_sh_weighted = csr_transition_sh_weighted/sum(csr_transition_sh_weighted)) 

if(show_views) {
  directional %>% arrange(-csr_transition_sh) %>% View()
}

cps_data %>%
  filter(!is.na(asecwth)) %>%
  group_by(year) %>%
  mutate(weight = asecwth/sum(asecwth, na.rm = T)) %>%
  ungroup() %>%
  filter(occ10ly != 9999, occ2010 != 9999, occ2010 %in% c(5240) | 
           occ10ly %in% c(5240), year >=2018, year <= 2020) %>%
  nrow()

print(xtable(directional %>%
               arrange(-csr_transition_sh_weighted) %>%
               mutate(`\\% of Customer Service Workers` = 100*csr_transition_sh_weighted,
                      `Prior Occupation (Code)` = sprintf("%s (%d)", str_to_title(other_occ_name),other_occ)) %>%
               filter(row_number() <= 10) %>%
               select(`Prior Occupation (Code)`, `\\% of Customer Service Workers`),
             align = "ll|c"),
      include.rownames = F, 
      include.colnames = T,
      sanitize.text.function = identity,
      format.args = list(big.mark = ",", decimal.mark = "."),
      file = file.path(output.path, "transitions.tex"))


