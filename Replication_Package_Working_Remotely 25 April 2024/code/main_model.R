#### --.--------------------------------------------------------------------------------- ####
##### Demand Estimates #####
#### --.--------------------------------------------------------------------------------- ####
##### Mas and Pallais (2017) #####
#### ... Read in Data ####
mas_pallais <- readstata13::read.dta13(file.path(data.path, "demand_estimation/mas_pallais/experimentdata.dta")) %>%
  clean_names() 

names(mas_pallais)

mas_pallais <- mas_pallais %>%
  mutate(position_a = case_when(treatment_number  == 1 ~ "Flexible Schedule",
                                treatment_number ==2 ~   "Fixed M-F 9 am - 5 pm",
                                treatment_number ==3 ~   "Work from home",
                                treatment_number ==4 ~   "Flexible number of hours",
                                treatment_number ==5 ~   "Combined Flexible",
                                treatment_number %in% c(8,10,11,12) ~"Fixed M-F 9 am - 5 pm",
                                treatment_number==13 ~ "2nd Shift (M-F 3 pm - 11 pm)",
                                treatment_number %in% c(14,26) ~ "40 hours/week",
                                treatment_number %in% c(17, 18, 19, 20, 23) ~ "20 hours/week, fixed M-F"),
         position_b = case_when(treatment_number  %in% c(1, 3, 4, 5) ~ "Fixed M-F 9 am - 5 pm",
                                treatment_number ==2 ~   "Employer discretion",
                                treatment_number ==8 ~   "Irregular Schedule, Consistent number of hours",
                                treatment_number ==10 ~"Mornings (Fixed M-F 7 am - 3 pm)",
                                treatment_number ==11 ~"Afternoon/Evenings (Fixed M-F 12 pm - 8 pm)",
                                treatment_number ==12 ~"Weekends (Fixed Th-M 9 am - 5 pm)",
                                treatment_number ==13 ~"1st Shift (M-F 7 am - 3 pm)",
                                treatment_number ==14 ~"20 hours/week",
                                treatment_number ==17 ~"20 hours/week, flexible schedule",
                                treatment_number ==18 ~"20 hours/week, flexible number of hours",
                                treatment_number ==19 ~"20 hours/week, work from home",
                                treatment_number ==20 ~"20 hours/week, employer discretion",
                                treatment_number ==23 ~"20 hours/week, combined flexible",
                                treatment_number ==26 ~"50 hours/week"))

if(show_views) {
  mas_pallais %>% 
  group_by(treatment_number, position_a, position_b) %>%
  summarise(count=n()) %>%
  ungroup() %>%
  View()
}


#### ... Demand curve for WFH ####
wfh_mas_pallais <- mas_pallais %>%
  filter(mainsample==1, position_a == "Work from home")

# This is based on the share of workers who answer trick questions incorrectly
inattention_sh <- 0.26

wfh_mas_pallais <- wfh_mas_pallais %>%
  mutate(pct_wagegap = 100*wagegap/17)

mylogit_mle <- function(theta0, theta1) {
  -sum(log(inv.logit(theta0 + wfh_mas_pallais$pct_wagegap*theta1)*(1-inattention_sh) + 
       0.5*inattention_sh)* wfh_mas_pallais$chose_position1 + 
    log((1-inv.logit(theta0 + wfh_mas_pallais$pct_wagegap*theta1))*(1-inattention_sh) + 
         0.5*(inattention_sh))* (1-wfh_mas_pallais$chose_position1))
}
fit <- glm(chose_position1 ~ pct_wagegap, family = 'binomial', wfh_mas_pallais)
summary(fit)
params <- stats4::mle(minuslog=mylogit_mle, start=list(theta0=coef(fit)[1],theta1=coef(fit)[2]))

mas_pallais_logit <- tibble(pct_wagegap = seq(-29, 29, 0.01))
mas_pallais_logit$odds <- exp(coef(params)["theta0"] + coef(params)["theta1"]*mas_pallais_logit$pct_wagegap)
mas_pallais_logit$prob <- mas_pallais_logit$odds/(1+mas_pallais_logit$odds)
mas_pallais_logit$odds_uncorr <- exp(coef(fit)[1]+ coef(fit)[2]*mas_pallais_logit$pct_wagegap)
mas_pallais_logit$prob_uncorr <- mas_pallais_logit$odds_uncorr/(1+mas_pallais_logit$odds_uncorr)

bind_rows(wfh_mas_pallais  %>%
            group_by(pct_wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_position1, na.rm=T)) %>%
            ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"),
          wfh_mas_pallais %>%
            group_by(pct_wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_position1, na.rm=T)) %>%
            ungroup() %>%
            mutate(`Inattention Correction` = "Corrected",
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  ggplot(aes(x = pct_wagegap, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(mapping = aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  #geom_vline(xintercept = 0.053*14, linetype = "dashed") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(pct_wagegap = coef(fit)[1]/(-coef(fit)[2]) + 3,
                          choose_wfh = 100*0.95,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 2),
                                               "%")),
            mapping = aes(x = pct_wagegap, y = choose_wfh, label = label),
            size = 5) + 
  labs(x = expression(atop("Price of WFH Option", 100 %.% (w["On-Site"] - w["WFH Option"])/bar(w))), y = "% Choosing WFH Option") + 
   scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), limits = 100*c(-0.075, 1.2)) + 
 #geom_line(data = logit_fits, mapping=aes(x = pct_wagegap, y = choose_wfh, shape = "Uncorrected")) +
  #geom_line(data = logit_fits_corr, mapping=aes(x = pct_wagegap, y = choose_wfh, shape = "Corrected")) +
  geom_line(data = mas_pallais_logit %>%
              group_by(pct_wagegap) %>%
              summarise(prob = mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = pct_wagegap, y= 100*prob, linetype = `Inattention Correction`)) + 
  geom_line(data = mas_pallais_logit %>%
              group_by(pct_wagegap) %>%
              summarise(prob_uncorr = mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = pct_wagegap, y= 100*prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_x_continuous(breaks = seq(-30, 30, 5), limits = c(-30, 30)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1))  + coord_flip()
ggsave(file.path(output.path, sprintf("demand_estimation_mas_pallais.pdf")), width = 8, height = 5.75, dpi = 300)




##### Lewandowski et al (2024) #####
#### ... Read in Data ####
full_lew <- readstata13::read.dta13(file.path(data.path, "demand_estimation/lewandowski_et_al/LLS_worker_data_ENG.dta")) %>%
  clean_names() 

# limit to employed workers
lewandowski <- full_lew %>%
  filter(jobseeker == 0)

names(lewandowski)

#### ... Demand curve for Hybrid ####
hybrid_lewandowski <- lewandowski %>%
  filter(home_office_freq == "2 or 3 days a week from home, and 2 or 3 days a week in the office") %>%
  mutate(chose_wfh = choice_b, # ifelse(order_ba==1, choice_b, choice_a),
         wagegap = 100*(wage1-wage2)/wage1 ) #ifelse(order_ba==1, (wage1-wage2)/wage1, (wage2-wage1)/wage1))

# This assumes comparable inattention as in Maestas et al
inattention_sh <- 0.35

mylogit_mle <- function(theta0, theta1) {
  -sum(log(inv.logit(theta0 + hybrid_lewandowski$wagegap*theta1)*(1-inattention_sh) + 
             0.5*inattention_sh)* hybrid_lewandowski$chose_wfh + 
         log((1-inv.logit(theta0 + hybrid_lewandowski$wagegap*theta1))*(1-inattention_sh) + 
               0.5*(inattention_sh))* (1-hybrid_lewandowski$chose_wfh))
}
fit <- glm(chose_wfh ~ wagegap, family = 'binomial', hybrid_lewandowski)
summary(fit)
params <- stats4::mle(minuslog=mylogit_mle, start=list(theta0=coef(fit)[1],theta1=coef(fit)[2]))

hybrid_lewandowski_logit <- tibble(wagegap = seq(-30, 30, 0.01))
hybrid_lewandowski_logit$odds <- exp(coef(params)["theta0"] + coef(params)["theta1"]*hybrid_lewandowski_logit$wagegap)
hybrid_lewandowski_logit$prob <- hybrid_lewandowski_logit$odds/(1+hybrid_lewandowski_logit$odds)
hybrid_lewandowski_logit$odds_uncorr <- exp(coef(fit)[1]+ coef(fit)[2]*hybrid_lewandowski_logit$wagegap)
hybrid_lewandowski_logit$prob_uncorr <- hybrid_lewandowski_logit$odds_uncorr/(1+hybrid_lewandowski_logit$odds_uncorr)


bind_rows(hybrid_lewandowski  %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"),
          hybrid_lewandowski %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>%
            mutate(`Inattention Correction` = "Corrected",
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  ggplot(aes(x = wagegap, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  labs(x = expression(atop("Price of Hybrid", 100 %.% (w["On-Site"] - w["Hybrid"])/bar(w))), y = "% Choosing Hybrid") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), 
             linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(wagegap = coef(fit)[1]/(-coef(fit)[2]) + 2.5,
                          choose_wfh = 100*0.9,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 1), "%")),
            mapping = aes(x = wagegap, y = choose_wfh, label = label),
            size = 5) + 
  geom_line(data = hybrid_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob = 100*mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = wagegap, y= prob, linetype = `Inattention Correction`)) + 
  geom_line(data = hybrid_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob_uncorr = 100*mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = wagegap, y= prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), 
                     limits = 100*c(-0.075, 1.2)) + 
  scale_x_continuous(breaks = seq(-30, 30, 5), 
                     limits = 100*c(-0.3, 0.3)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1))  + coord_flip()
ggsave(file.path(output.path, sprintf("demand_estimation_hybrid_lewandowski.pdf")), width = 8, height = 5.75, dpi = 300)


#### ......... Sales/Retail Service Workers #####
hybrid_lewandowski <- lewandowski %>%
  filter(occupation_2_digit == 52, home_office_freq == "2 or 3 days a week from home, and 2 or 3 days a week in the office") %>%
  mutate(chose_wfh = choice_b, # ifelse(order_ba==1, choice_b, choice_a),
         wagegap = 100*(wage1-wage2)/wage1 ) #ifelse(order_ba==1, (wage1-wage2)/wage1, (wage2-wage1)/wage1))

# This assumes comparable inattention as in Maestas et al
inattention_sh <- 0.35

mylogit_mle <- function(theta0, theta1) {
  -sum(log(inv.logit(theta0 + hybrid_lewandowski$wagegap*theta1)*(1-inattention_sh) + 
             0.5*inattention_sh)* hybrid_lewandowski$chose_wfh + 
         log((1-inv.logit(theta0 + hybrid_lewandowski$wagegap*theta1))*(1-inattention_sh) + 
               0.5*(inattention_sh))* (1-hybrid_lewandowski$chose_wfh))
}
fit <- glm(chose_wfh ~ wagegap, family = 'binomial', hybrid_lewandowski)
summary(fit)
params <- stats4::mle(minuslog=mylogit_mle, start=list(theta0=coef(fit)[1],theta1=coef(fit)[2]))

hybrid_lewandowski_logit <- tibble(wagegap = seq(-30, 30, 0.01))
hybrid_lewandowski_logit$odds <- exp(coef(params)["theta0"] + coef(params)["theta1"]*hybrid_lewandowski_logit$wagegap)
hybrid_lewandowski_logit$prob <- hybrid_lewandowski_logit$odds/(1+hybrid_lewandowski_logit$odds)
hybrid_lewandowski_logit$odds_uncorr <- exp(coef(fit)[1]+ coef(fit)[2]*hybrid_lewandowski_logit$wagegap)
hybrid_lewandowski_logit$prob_uncorr <- hybrid_lewandowski_logit$odds_uncorr/(1+hybrid_lewandowski_logit$odds_uncorr)


bind_rows(hybrid_lewandowski  %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"),
          hybrid_lewandowski %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>%
            mutate(`Inattention Correction` = "Corrected",
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  ggplot(aes(x = wagegap, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  labs(x = expression(atop("Price of Hybrid", 100 %.% (w["On-Site"] - w["Hybrid"])/bar(w))), y = "% Choosing Hybrid") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), 
             linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(wagegap = coef(fit)[1]/(-coef(fit)[2]) + 2.5,
                          choose_wfh = 100*0.9,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 1), "%")),
            mapping = aes(x = wagegap, y = choose_wfh, label = label),
            size = 5) + 
  geom_line(data = hybrid_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob = 100*mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = wagegap, y= prob, linetype = `Inattention Correction`)) + 
  geom_line(data = hybrid_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob_uncorr = 100*mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = wagegap, y= prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), 
                     limits = 100*c(-0.075, 1.2)) + 
  scale_x_continuous(breaks = seq(-30, 30, 5), 
                     limits = 100*c(-0.3, 0.3)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1))  + coord_flip()
ggsave(file.path(output.path, sprintf("demand_estimation_hybrid_lewandowski_sales.pdf")), width = 8, height = 5.75, dpi = 300)

#### ... Demand curve for Remote ####
wfh_lewandowski <- lewandowski %>%
  filter(home_office_freq == "5 days a week from home without being able to work in the office") %>%
  mutate(chose_wfh = choice_b, # ifelse(order_ba==1, choice_b, choice_a),
         wagegap = 100*(wage1-wage2)/wage1) #ifelse(order_ba==1, (wage1-wage2)/wage1, (wage2-wage1)/wage1))


inattention_sh <- 0.35

mylogit_mle <- function(theta0, theta1) {
  -sum(log(inv.logit(theta0 + wfh_lewandowski$wagegap*theta1)*(1-inattention_sh) + 
             0.5*inattention_sh)* wfh_lewandowski$chose_wfh + 
         log((1-inv.logit(theta0 + wfh_lewandowski$wagegap*theta1))*(1-inattention_sh) + 
               0.5*(inattention_sh))* (1-wfh_lewandowski$chose_wfh))
}
fit <- glm(chose_wfh ~ wagegap, family = 'binomial', wfh_lewandowski)
summary(fit)
params <- stats4::mle(minuslog=mylogit_mle, start=list(theta0=coef(fit)[1],theta1=coef(fit)[2]))

wfh_lewandowski_logit <- tibble(wagegap = seq(-30, 30, 0.01))
wfh_lewandowski_logit$odds <- exp(coef(params)["theta0"] + coef(params)["theta1"]*wfh_lewandowski_logit$wagegap)
wfh_lewandowski_logit$prob <- wfh_lewandowski_logit$odds/(1+wfh_lewandowski_logit$odds)
wfh_lewandowski_logit$odds_uncorr <- exp(coef(fit)[1]+ coef(fit)[2]*wfh_lewandowski_logit$wagegap)
wfh_lewandowski_logit$prob_uncorr <- wfh_lewandowski_logit$odds_uncorr/(1+wfh_lewandowski_logit$odds_uncorr)


bind_rows(wfh_lewandowski  %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"),
          wfh_lewandowski %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>%
            mutate(`Inattention Correction` = "Corrected",
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  ggplot(aes(x = wagegap, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  labs(x = expression(atop("Price of Fully Remote", 100 %.% (w["On-Site"] - w["Fully Remote"])/bar(w))), y = "% Choosing Fully Remote") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), 
             linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(wagegap = coef(fit)[1]/(-coef(fit)[2]) + 2.5,
                          choose_wfh = 100*0.9,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 1), "%")),
            mapping = aes(x = wagegap, y = choose_wfh, label = label),
            size = 5) + 
  geom_line(data = wfh_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob = 100*mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = wagegap, y= prob, linetype = `Inattention Correction`)) + 
  geom_line(data = wfh_lewandowski_logit %>%
              group_by(wagegap) %>%
              summarise(prob_uncorr = 100*mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = wagegap, y= prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), 
                     limits = 100*c(-0.075, 1.2)) + 
  scale_x_continuous(breaks = seq(-30, 30, 5), 
                     limits = 100*c(-0.3, 0.3)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1))  + coord_flip()
ggsave(file.path(output.path, sprintf("demand_estimation_fully_wfh_lewandowski.pdf")), width = 8, height = 5.75, dpi = 300)



#### ......... Sales/Retail Service Workers #####
wfh_lewandowski <- lewandowski %>%
  filter(jobseeker==0, occupation_2_digit == 52, home_office_freq == "5 days a week from home without being able to work in the office") %>%
  mutate(chose_wfh = choice_b, # ifelse(order_ba==1, choice_b, choice_a),
         wagegap = 100*(wage1-wage2)/wage1) #ifelse(order_ba==1, (wage1-wage2)/wage1, (wage2-wage1)/wage1))

inattention_sh <- 0.35

mylogit_mle <- function(theta0, theta1) {
  -sum(log(inv.logit(theta0 + wfh_lewandowski$wagegap*theta1)*(1-inattention_sh) + 
             0.5*inattention_sh)* wfh_lewandowski$chose_wfh + 
         log((1-inv.logit(theta0 + wfh_lewandowski$wagegap*theta1))*(1-inattention_sh) + 
               0.5*(inattention_sh))* (1-wfh_lewandowski$chose_wfh))
}
fit <- glm(chose_wfh ~ wagegap, family = 'binomial', wfh_lewandowski)
summary(fit)
params <- stats4::mle(minuslog=mylogit_mle, start=list(theta0=coef(fit)[1],theta1=coef(fit)[2]))

wfh_lewandowski_sales_logit <- tibble(wagegap = seq(-30, 30, 0.01))
wfh_lewandowski_sales_logit$odds <- exp(coef(params)["theta0"] + coef(params)["theta1"]*wfh_lewandowski_sales_logit$wagegap)
wfh_lewandowski_sales_logit$prob <- wfh_lewandowski_sales_logit$odds/(1+wfh_lewandowski_sales_logit$odds)
wfh_lewandowski_sales_logit$odds_uncorr <- exp(coef(fit)[1]+ coef(fit)[2]*wfh_lewandowski_sales_logit$wagegap)
wfh_lewandowski_sales_logit$prob_uncorr <- wfh_lewandowski_sales_logit$odds_uncorr/(1+wfh_lewandowski_sales_logit$odds_uncorr)


bind_rows(wfh_lewandowski  %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"),
          wfh_lewandowski %>%
            group_by(wagegap) %>%
            summarise(count=n(),
                      choose_wfh = mean(chose_wfh, na.rm=T)) %>%
            ungroup() %>%
            mutate(`Inattention Correction` = "Corrected",
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  ggplot(aes(x = wagegap, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  labs(x = expression(atop("Price of Fully Remote", 100 %.% (w["On-Site"] - w["Fully Remote"])/bar(w))), y = "% Choosing Fully Remote") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), 
             linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(wagegap = coef(fit)[1]/(-coef(fit)[2]) + 2.5,
                          choose_wfh = 100*0.9,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 1), "%")),
            mapping = aes(x = wagegap, y = choose_wfh, label = label),
            size = 5) + 
  geom_line(data = wfh_lewandowski_sales_logit %>%
              group_by(wagegap) %>%
              summarise(prob = 100*mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = wagegap, y= prob, linetype = `Inattention Correction`)) + 
  geom_line(data = wfh_lewandowski_sales_logit %>%
              group_by(wagegap) %>%
              summarise(prob_uncorr = 100*mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = wagegap, y= prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), 
                     limits = 100*c(-0.075, 1.2)) + 
  scale_x_continuous(breaks = seq(-30, 30, 5), 
                     limits = 100*c(-0.3, 0.3)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1))  + coord_flip() 
ggsave(file.path(output.path, sprintf("demand_estimation_fully_wfh_lewandowski_sales_retail.pdf")), width = 8, height = 5.75, dpi = 300)





#####  Maestas et al (2023) #####
#### ... Read in Data ####
alp <- readstata13::read.dta13(file.path(data.path, "demand_estimation/maestas_et_al/SP_extract.dta")) %>%
  clean_names()

names(alp)

alp <- alp %>% 
  mutate(choose_1 = ifelse(is.na(comparison), NA, ifelse(str_detect(comparison, "Prefer Job A"), 1, 0)),
         lnwage_1 = log(wage*wage_multiplier_1),
         lnwage_2 = log(wage*wage_multiplier_2),
         lnearn_1 = log(wage*wage_multiplier_1*hours_1),
         lnearn_2 = log(wage*wage_multiplier_2*hours_2))

table(alp$choose_1)

alp <- alp %>%
  mutate(b_telecommute_1 = ifelse(telecommute_1 == 2, 1, 0),
         b_telecommute_2 = ifelse(telecommute_2 == 2, 1, 0),
         b_flexible_1 =  ifelse(flexible_1 == 2, 1, 0),
         b_flexible_2 = ifelse(flexible_2 == 2, 1, 0),
         b_relaxed_1 =  ifelse(pace_1 == 2, 1, 0),
         b_relaxed_2 = ifelse(pace_2 == 2, 1, 0),
         b_byself_1 =  ifelse(workwithothers_1 == 1, 1, 0),
         b_byself_2 = ifelse(workwithothers_2 == 1, 1, 0),
         b_teamownperf_1 =  ifelse(workwithothers_1 == 3, 1, 0),
         b_teamownperf_2 = ifelse(workwithothers_2 == 3, 1, 0),
         b_team_joint_perf_1 =  ifelse(workwithothers_1 == 2, 1, 0),
         b_team_joint_perf_2 = ifelse(workwithothers_2 == 2, 1, 0),
         b_physical_sitting_1 =  ifelse(physical_1 == 1, 1, 0),
         b_physical_sitting_2 = ifelse(physical_2 == 1, 1, 0),
         b_physical_moderate_1 =  ifelse(physical_1 == 2, 1, 0),
         b_physical_moderate_2 = ifelse(physical_2 == 2, 1, 0),
         b_physical_heavy_1 =  ifelse(physical_1 == 3, 1, 0),
         b_physical_heavy_2 = ifelse(physical_2 == 3, 1, 0),
         b_pace_relaxed_1 =  ifelse(pace_1 == 2, 1, 0),
         b_pace_relaxed_2 = ifelse(pace_2 == 2, 1, 0),
         b_autonomy_1 =  ifelse(independence_1 == 2, 1, 0),
         b_autonomy_2 = ifelse(independence_2 == 2, 1, 0),
         b_pto_10_1 =  ifelse(pto_1 == 10, 1, 0),
         b_pto_10_2 = ifelse(pto_2 == 10, 1, 0),
         b_pto_20_1 =  ifelse(pto_1 == 20, 1, 0),
         b_pto_20_2 = ifelse(pto_2 == 20, 1, 0),
         b_training_1 =  ifelse(training_1 == 1, 1, 0),
         b_training_2 = ifelse(training_2 == 1, 1, 0),
         b_meaning_1 =  ifelse(servingothers_1 == 1, 1, 0),
         b_meaning_2 = ifelse(servingothers_2 == 1, 1, 0),
         comp_telecommute = b_telecommute_1 - b_telecommute_2,
         comp_flexible = b_flexible_1 - b_flexible_2,
         comp_hours = hours_1 - hours_2,
         comp_lnwage = log(wage_multiplier_1*wage) - log(wage_multiplier_2*wage),
         comp_lnearn = log(wage*wage_multiplier_1*hours_1) - log(wage*wage_multiplier_2*hours_2),
         comp_team_own_perf=b_teamownperf_1-b_teamownperf_2,
         comp_team_joint_perf = b_team_joint_perf_1 - b_team_joint_perf_2,
         comp_byself=b_byself_1-b_byself_2,
         comp_physical_moderate=b_physical_moderate_1-b_physical_moderate_2,
         comp_physical_sitting=b_physical_sitting_1 - b_physical_sitting_2,
         comp_physical_heavy = b_physical_heavy_1 - b_physical_heavy_2,
         comp_pace_relaxed=b_pace_relaxed_1-b_pace_relaxed_2,
         comp_autonomy=b_autonomy_1 - b_autonomy_2,
         comp_pto_10=b_pto_10_1 - b_pto_10_2,
         comp_pto_20=b_pto_20_1 - b_pto_20_2,
         comp_training=b_training_1-b_training_2,
         comp_meaning=b_meaning_1-b_meaning_2)

alp <- alp %>%
  arrange(id, num) %>%
  mutate(i = row_number()) %>%
  ungroup()
n_distinct(alp)
nrow(alp)

w <- mean(alp$wage, na.rm = T)


wide_fit <- felm(choose_1 ~ comp_lnwage + comp_telecommute + comp_flexible  + comp_byself +comp_physical_moderate +
                   comp_physical_sitting + comp_pace_relaxed + comp_autonomy + comp_pto_10 + comp_pto_20 + 
                   comp_training + comp_meaning + comp_team_own_perf + comp_byself | 0 | 0 | prim_key, data = alp %>%
                   mutate(comp_choose = choose_1 - (1-choose_1)))
(wide_ratio <- coef(wide_fit)["comp_telecommute"]/coef(wide_fit)["comp_lnwage"])
(wide_ratio_se <- coef(summary(wide_fit))["comp_telecommute", 2]/coef(summary(wide_fit))["comp_lnwage", 2])
(wide_wtp <- w*(1-exp(-wide_ratio)))
(wide_wtp_pct <- 100*(1-exp(-wide_ratio)))

#### ... Sample Restrictions ####
# Participate in discrete choice
n_distinct(alp$prim_key)
alp_lim <- alp %>% filter(!is.na(choose_1))
n_distinct(alp_lim$prim_key)

# Currently working
alp_lim <- alp_lim %>% filter(workhistory=="I am currently employed.")
n_distinct(alp_lim$prim_key)

# Working age (not likely in school)
alp_lim <- alp_lim %>% filter(age >24,!is.na(age))
n_distinct(alp_lim$prim_key)

# Non-missing and non-outlier wage
alp_lim <- alp_lim %>% filter(!is.na(wage), !(wage >500), !(wage <1), !is.na(earnings_units_1))
n_distinct(alp_lim$prim_key)

# Non-missing amenities
alp_lim <- alp_lim %>% filter(!is.na(controloverhours), !is.na(telecommute), !is.na(physicaldemands),
                              !is.na(pace), !is.na(independence), !(is.na(pto) & is.na(pto_asneeded)),
                              !is.na(workingwithothers), !is.na(training), !is.na(servingothers))
n_distinct(alp_lim$prim_key)

# Non-outlier hours
alp_lim <- alp_lim %>% filter(hours >=10, hours <= 65)
n_distinct(alp_lim$prim_key)

# Can be weighted to match CPS
alp_lim <- alp_lim %>% filter(!is.na(weight))
n_distinct(alp_lim$prim_key)

#### ... Demand curve for WFH ####
df_wfh <- alp_lim %>%
  filter(comp_telecommute!=0) %>%
  mutate(wfh_job = ifelse(b_telecommute_1==1, 1, 2),
         wfh = ifelse(wfh_job==1, b_telecommute_1, b_telecommute_2),
         pct_price_wfh = ifelse(wfh_job == 1, 100*(wage_multiplier_2*wage-wage_multiplier_1*wage)/((wage_multiplier_2*wage)),
                                100*(wage_multiplier_1*wage-wage_multiplier_2*wage)/((wage_multiplier_1*wage))),
         ln_price_wfh = ifelse(wfh_job == 1, lnwage_2-lnwage_1,
                                lnwage_1-lnwage_2)) %>%
  mutate(q20 = case_when(pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight, 0.05) ~ "Q1",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.1) ~ "Q2",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.15) ~ "Q3",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.2) ~ "Q4",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.25) ~ "Q5",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.3) ~ "Q6",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.35) ~ "Q7",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.4) ~ "Q8",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.45) ~ "Q9",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.5) ~ "Q10",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.55) ~ "Q11",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.6) ~ "Q12",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.65) ~ "Q13",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.7) ~ "Q14",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.75) ~ "Q15",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.8) ~ "Q16",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.85) ~ "Q17",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.9) ~ "Q18",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,0.95) ~ "Q19",
                         pct_price_wfh <= weighted.quantile(pct_price_wfh, w = weight,1) ~ "Q20",
                         T ~ "Q20")) %>%
  mutate(choose_wfh = ifelse(wfh_job==1, choose_1, 1-choose_1),
         comp_flexible = ifelse(wfh_job==1, comp_flexible, -comp_flexible),
         comp_byself = ifelse(wfh_job==1, comp_byself, -comp_byself),
         comp_physical_moderate = ifelse(wfh_job==1, comp_physical_moderate, -comp_physical_moderate),
         comp_physical_heavy = ifelse(wfh_job==1, comp_physical_heavy, -comp_physical_heavy),
         comp_team_joint_perf = ifelse(wfh_job==1, comp_team_joint_perf, -comp_team_joint_perf),
         comp_pace_relaxed = ifelse(wfh_job==1, comp_pace_relaxed, -comp_pace_relaxed),
         comp_autonomy = ifelse(wfh_job==1, comp_autonomy, -comp_autonomy),
         comp_pto_10 = ifelse(wfh_job==1, comp_pto_10, -comp_pto_10),
         comp_pto_20 = ifelse(wfh_job==1, comp_pto_20, -comp_pto_20),
         comp_training = ifelse(wfh_job==1, comp_training, -comp_training),
         comp_meaning = ifelse(wfh_job==1, comp_meaning, -comp_meaning),
         comp_team_own_perf = ifelse(wfh_job==1, comp_team_own_perf, -comp_team_own_perf),
         comp_byself = ifelse(wfh_job==1, comp_byself, -comp_byself),
         comp_hours = ifelse(wfh_job==1, comp_hours, -comp_hours),
         pos_price_wfh = ifelse(ln_price_wfh>0, 1, 0))

fit <- glm(choose_wfh ~ pct_price_wfh  +
             comp_flexible  + comp_byself +comp_physical_moderate +
             comp_physical_heavy + comp_pace_relaxed + comp_autonomy + comp_pto_10 + comp_pto_20 + 
             comp_training + comp_meaning + comp_team_joint_perf +comp_hours, family = 'binomial', df_wfh,
           weights=df_wfh %>% pull(weight))
summary(fit)
length(coef(fit))

q_fit <- glm(choose_wfh ~ q20-1  +
             comp_flexible  + comp_byself +comp_physical_moderate +
             comp_physical_heavy + comp_pace_relaxed + comp_autonomy + comp_pto_10 + comp_pto_20 + 
             comp_training + comp_meaning + comp_team_joint_perf +comp_hours, family = 'binomial', df_wfh,
           weights=df_wfh %>% pull(weight))
summary(q_fit)

inattention_sh <- 0.35
mylogit_mle_alp <- function(theta0, theta1,
                            beta_comp_flexible, 
                            beta_comp_byself,
                            beta_comp_physical_moderate,
                            beta_comp_physical_heavy,
                            beta_comp_pace_relaxed, beta_comp_autonomy, 
                            beta_comp_pto_10, beta_comp_pto_20, 
                            beta_comp_training, beta_comp_meaning, beta_comp_team_joint_perf, beta_comp_hours) {
  -sum(log(inv.logit(theta0 + 
                       df_wfh$pct_price_wfh*theta1 + 
                       df_wfh$comp_flexible*beta_comp_flexible +
                       df_wfh$comp_byself*beta_comp_byself +
                       df_wfh$comp_physical_moderate*beta_comp_physical_moderate + 
                       df_wfh$comp_physical_heavy*beta_comp_physical_heavy + 
                       df_wfh$comp_pace_relaxed*beta_comp_pace_relaxed + 
                       df_wfh$comp_autonomy*beta_comp_autonomy + 
                       df_wfh$comp_pto_10*beta_comp_pto_10 + 
                       df_wfh$comp_pto_20*beta_comp_pto_20 + 
                       df_wfh$comp_meaning*beta_comp_meaning + 
                       df_wfh$comp_training*beta_comp_training + 
                       df_wfh$comp_team_joint_perf*beta_comp_team_joint_perf + 
                       df_wfh$comp_hours*beta_comp_hours )*(1-inattention_sh) + 
             0.5*inattention_sh)* df_wfh$choose_wfh + 
         log((1-inv.logit(theta0 + 
                            df_wfh$pct_price_wfh*theta1 + 
                            df_wfh$comp_flexible*beta_comp_flexible +
                            df_wfh$comp_byself*beta_comp_byself +
                            df_wfh$comp_physical_moderate*beta_comp_physical_moderate + 
                            df_wfh$comp_physical_heavy*beta_comp_physical_heavy + 
                            df_wfh$comp_pace_relaxed*beta_comp_pace_relaxed + 
                            df_wfh$comp_autonomy*beta_comp_autonomy + 
                            df_wfh$comp_pto_10*beta_comp_pto_10 + 
                            df_wfh$comp_pto_20*beta_comp_pto_20 + 
                            df_wfh$comp_meaning*beta_comp_meaning + 
                            df_wfh$comp_training*beta_comp_training + 
                            df_wfh$comp_team_joint_perf*beta_comp_team_joint_perf + 
                            df_wfh$comp_hours*beta_comp_hours))*(1-inattention_sh) + 
               0.5*(inattention_sh))* (1-df_wfh$choose_wfh))
}
params <- stats4::mle(minuslog=mylogit_mle_alp, start=list(theta0=coef(fit)[1], theta1=coef(fit)[2],
                                                       beta_comp_flexible=coef(fit)[3], 
                                                       beta_comp_byself=coef(fit)[4],
                                                       beta_comp_physical_moderate=coef(fit)[5],
                                                       beta_comp_physical_heavy=coef(fit)[6],
                                                       beta_comp_pace_relaxed=coef(fit)[7], beta_comp_autonomy=coef(fit)[8], 
                                                       beta_comp_pto_10=coef(fit)[9], beta_comp_pto_20=coef(fit)[10], 
                                                       beta_comp_training=coef(fit)[11], beta_comp_meaning=coef(fit)[12], 
                                                       beta_comp_team_joint_perf=coef(fit)[13], beta_comp_hours=coef(fit)[14]))


alp_logit <- tibble(pct_price_wfh = seq(-33, 33, 0.01))

alp_logit$odds <- exp(coef(params)["theta0"] + 
                     coef(params)["theta1"]*alp_logit$pct_price_wfh)
alp_logit$prob <- alp_logit$odds/(1+alp_logit$odds)

alp_logit$odds_uncorr <- exp(coef(fit)[1] + 
                            coef(fit)[2]*alp_logit$pct_price_wfh)
alp_logit$prob_uncorr <- alp_logit$odds_uncorr/(1+alp_logit$odds_uncorr)

bind_rows(summarise_fit(q_fit, "q")  %>%
            mutate(`Inattention Correction` = "Uncorrected") %>%
            mutate(q20 = str_extract(input, "Q[0-9]*"),
                   choose_wfh=exp(coef)/(1 + exp(coef))),
          summarise_fit(q_fit, "q")  %>%
            mutate(q20 = str_extract(input, "Q[0-9]*"),
                   `Inattention Correction` = "Corrected",
                   choose_wfh=exp(coef)/(1 + exp(coef)),
                   choose_wfh= (choose_wfh - inattention_sh*0.5)/(1-inattention_sh))) %>%
  filter(!is.na(q20)) %>%
  left_join(df_wfh %>%
              group_by(q20) %>%
              summarise(count=n(),
                        pct_price_wfh = mean(pct_price_wfh, na.rm=T),
                        raw_choose_wfh = mean(choose_wfh, na.rm=T)) %>%
              ungroup(), by = "q20") %>%
  ggplot(aes(x = pct_price_wfh, y = 100*choose_wfh)) + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_point(aes(shape = `Inattention Correction`, alpha = `Inattention Correction`), size = 2.5) +
  labs(x = expression(atop("Price of WFH Option", 100 %.% (w["On-Site"] - w["WFH Option"])/bar(w))), y = "% Choosing WFH Option") + 
  geom_vline(xintercept = coef(fit)[1]/(-coef(fit)[2]), 
             linetype = "dotted") + g15c_style + 
  geom_text(data = tibble(pct_price_wfh = coef(fit)[1]/(-coef(fit)[2]) + 2.5,
                          choose_wfh = 90,
                          label = paste0("Avg. WTP = ", round(coef(fit)[1]/(-coef(fit)[2]), 1), "%")),
            mapping = aes(x = pct_price_wfh, y = choose_wfh, label = label),
            size = 5) + 
  geom_line(data = alp_logit %>%
              group_by(pct_price_wfh) %>%
              summarise(prob = 100*mean(prob, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Corrected"), 
            mapping = aes(x = pct_price_wfh, y= prob, linetype = `Inattention Correction`)) + 
  geom_line(data = alp_logit %>%
              group_by(pct_price_wfh) %>%
              summarise(prob_uncorr = 100*mean(prob_uncorr, na.rm=T)) %>%
              ungroup() %>% mutate(`Inattention Correction` = "Uncorrected"), 
            mapping = aes(x = pct_price_wfh, y= prob_uncorr, linetype = `Inattention Correction`)) + 
  scale_y_continuous(breaks = 100*seq(0, 1.2, 0.2), 
                     limits = 100*c(-0.075, 1.2)) + 
  #scale_x_continuous(breaks = seq(-5, 5, 1), limits = c(-5, 5)) + 
  scale_shape_manual(values = g15c_shapes[c(1, 5)]) + 
  scale_alpha_manual(values = c(1,1)) + coord_flip()  
ggsave(file.path(output.path, sprintf("demand_estimation_maestas.pdf")), width = 8, height = 5.75, dpi = 300)



#### Summarizing Samples #####
mp_n_respondents <- nrow(mas_pallais %>% filter(position_a == "Work from home"))
mp_female <- mean(mas_pallais %>% filter(position_a == "Work from home") %>% pull(female), na.rm=T)
mp_edu_college <- mean(readstata13::read.dta13(file.path(data.path, "demand_estimation/mas_pallais/experiment_education.dta")) %>%
                 clean_names() %>% mutate(college = ed_collegedeg | ed_morethancol) %>% pull(college), na.rm=T)
mp_employed <- mean(readstata13::read.dta13(file.path(data.path, "demand_estimation/mas_pallais/experiment_employmentstatus.dta")) %>%
                         clean_names() %>% pull(emp_emp), na.rm=T)
mp_race_white <- mean(readstata13::read.dta13(file.path(data.path, "demand_estimation/mas_pallais/experiment_race.dta")) %>%
                      clean_names() %>% pull(race_white), na.rm=T)
mp_age_under30 <- mean(readstata13::read.dta13(file.path(data.path, "demand_estimation/mas_pallais/experiment_age.dta")) %>%
                        clean_names() %>% pull(age_under30), na.rm=T)

alp_n_answers <- nrow(alp_lim )
alp_n_respondents <- n_distinct(alp_lim  %>% pull(prim_key))
alp_female <- mean(alp_lim  %>% pull(gender)=="yes", na.rm=T)
alp_edu_college <- mean(alp_lim  %>%  pull(educ1)==4, na.rm=T)
alp_all_employed <- mean(alp %>% pull(workhistory)=="I am currently employed.", na.rm=T)
alp_race_white <- mean(alp_lim %>% pull(ethnicity)=="White/Caucasian", na.rm=T)
alp_age_under30 <- mean(alp_lim %>% pull(age)<30, na.rm=T)
alp_can_wfh <- mean(alp_lim %>% pull(telecommute)=="yes", na.rm=T)

lew <- lewandowski %>%
  filter(jobseeker==0,  home_office_freq == "5 days a week from home without being able to work in the office") 
lew_n_answers <- nrow(lew)
lew_n_respondents <- n_distinct(lew  %>% pull(id_survey))
lew_female <- mean(lew  %>% pull(female), na.rm=T)
lew_edu_college <- mean(str_detect(lew$edu, "bachelor|doctoral"), na.rm=T)
lew_all_employed <- mean(full_lew %>% filter(home_office_freq == "5 days a week from home without being able to work in the office") %>% pull(jobseeker)==0, na.rm=T)
lew_age_under30 <- mean(lew %>% pull(age)<30, na.rm=T)
lew_only_wfh <- mean(lew %>% pull(worked_only_from_home)==1, na.rm=T)

lew_hybrid_n_answers <- nrow(lewandowski %>% filter(jobseeker==0,  home_office_freq != "5 days a week from home without being able to work in the office") )
lew_n_respondents <- n_distinct(lewandowski %>% filter(jobseeker==0,  home_office_freq != "5 days a week from home without being able to work in the office")   %>% pull(id_survey))

lew_sales <- lewandowski %>%
  filter(jobseeker==0, occupation_2_digit==52, home_office_freq == "5 days a week from home without being able to work in the office") 
lew_sales_n_answers <- nrow(lew_sales)
lew_sales_n_respondents <- n_distinct(lew_sales   %>% pull(id_survey))
lew_sales_female <- mean(lew_sales   %>% pull(female), na.rm=T)
lew_sales_edu_college <- mean(str_detect(lew_sales$edu, "bachelor|doctoral"), na.rm=T)
lew_sales_all_employed <- mean(full_lew %>% filter(occupation_2_digit==52,home_office_freq == "5 days a week from home without being able to work in the office") %>% pull(jobseeker)==0, na.rm=T)
lew_sales_age_under30 <- mean(lew_sales  %>% pull(age)<30, na.rm=T)
lew_sales_only_wfh <- mean(lew_sales  %>% pull(worked_only_from_home)==1, na.rm=T)


stats <- bind_rows(tibble(paper = "Mas and Pallais (2017)",
                 `% Female` = 100*mp_female,
                 `% Under 30` = 100*mp_age_under30,
                 `% College-Educated` = 100*mp_edu_college,
                 `% White` = 100*mp_race_white,
                 `% Employed in Sample` = 100*mp_employed,
                 `% Employed in Total` = 100*mp_employed,
                 `# Respondents in Sample` = mp_n_respondents),
          tibble(paper = "Maestas et al. (2023)",
                 `% Female` = 100*alp_female,
                 `% Under 30` = 100*alp_age_under30,
                 `% College-Educated` = 100*alp_edu_college,
                 `% White` = 100*alp_race_white,
                 `% Employed in Sample` = 100,
                 `% Employed in Total` = 100*alp_all_employed,
                 `# Respondents in Sample` = alp_n_respondents)) 
stats <- stats %>%
  pivot_longer(names(stats %>% select(-paper)), names_to= "Variable", values_to = "Value") %>%
  mutate(Value = str_trim(format(round(Value), big.mark = ",")),
         Value = ifelse(Value=="NA", "--", Value)) %>%
  pivot_wider(names_from="paper", values_from = "Value") 
stats


#### --.--------------------------------------------------------------------------------- ####
#### Firm Supply Estimates for Model ####
retailer_mu_wage <- 15.91 # this is the average take-home pay on-site pre-covid 
retailer_entry_wage <- 15 # this is the average entry pay 

retailer_learning_curve <- 0.20*4*40*retailer_entry_wage # new workers answer about 20% fewer calls per hour in their first month at the firm
retailer_explicit_week_of_training <- 689 # retailer's estimates based on both the trainer and trainee's time
retailer_other_costs <- 300 # these costs include advertising for jobs, creating new badges for workers, drug testing, etc.
retailer_tot_costs_per_new_hire <- retailer_learning_curve +  retailer_explicit_week_of_training + retailer_other_costs
retailer_attrition <- -(.0034*retailer_tot_costs_per_new_hire/(40))/retailer_mu_wage # based on reduction in attrition and internal estimates of the firm of the costs of hiring a replacement worker

retailer_treatment <- retailer_attrition + 0.03861 # this is the estimated effect on the call quantity measure in percentage terms
retailer_selection <- 0.07807 # this is the selection effect on call quantity in percentage terms

office_real_estate <- (100*20/(52*40)/retailer_mu_wage)
((retailer_treatment + retailer_selection)*retailer_mu_wage - office_real_estate)/retailer_mu_wage
((retailer_treatment)*retailer_mu_wage - office_real_estate)/retailer_mu_wage

#### --.--------------------------------------------------------------------------------- ####
#### Demand Estimates into Model ####
mas_pallais_logit <- mas_pallais_logit %>%
  mutate(` ` = "Demand\n   Mas & Pallais",
         sh = prob, 
         wtp = pct_wagegap)

mas_pallais_logit %>% 
  ggplot() + 
  geom_vline(xintercept = mas_pallais_logit %>%
               filter(wtp >= 100*retailer_treatment - 100*office_real_estate, 
                      wtp <= 100*(retailer_treatment + retailer_selection) - 100*office_real_estate) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_vline(xintercept = mas_pallais_logit %>%
               filter(wtp <= 100*(-.13 - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), linetype = "dotted", size = 1, color = "grey") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = mas_pallais_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                       wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection- office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -100*0.13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n   Mas & Pallais",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n   Mas & Pallais",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                mas_pallais_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                mas_pallais_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                mas_pallais_logit %>%
                                  filter(wtp <= -100*0.13 - 100*office_real_estate) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     limits = c(0,100),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(mas_pallais_logit %>%
                                                            filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                                                   wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(mas_pallais_logit %>%
                                                         filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                                                wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==max(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))),
                                expr(tilde(Q)["B"] == !!(round(mas_pallais_logit %>%
                                                                 filter(wtp <= -100*0.13 - 100*office_real_estate) %>%
                                                                 arrange(sh) %>% filter(sh==min(sh)) %>%
                                                                            mutate(sh=100*sh) %>%
                                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  guides(color = "none", shape = "none", linetype = "none", alpha = "none") + 
  #annotate("text", y = 4, x = 5, label = "D", size = 5) + 
  #annotate("text", y = 14*0.1068 + 0.4- 100*20/(52*40), x = 12, label = "Firm Cost", size = 4.8) + 
  labs(x = "Quantity of Remote Work (%)",
       y = "Price of Remote Work (%\U0394w)")  + 
  theme(axis.ticks.length=unit(0, "cm"))
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_mas_pallais.pdf"), width = 5.5, height = 5, dpi = 300)


mas_pallais_logit %>% 
  mutate(` ` = "Demand") %>%
  ggplot() + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("Firm Cost = Treatment - Rent - Turnover + Selection",
                                   "Social Cost = Treatment - Rent - Turnover",
                                   "Bloom et al. Treatment - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.justification = "bottom",
        legend.key.size = unit(1.0, "cm"),
        legend.spacing.y = unit(-0.25, 'cm')) +
  scale_linetype_manual(breaks = c("Demand",
                                   "Firm Cost = Treatment - Rent - Turnover + Selection",
                                   "Social Cost = Treatment - Rent - Turnover",
                                   "Bloom et al. Treatment - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_color_manual(breaks = c("Demand",
                                "Firm Cost = Treatment - Rent - Turnover + Selection",
                                "Social Cost = Treatment - Rent - Turnover",
                                "Bloom et al. Treatment - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
   labs(x = "Quantity of Remote Work (%)",
       y = "Price of Remote Work (\U0394w)") +
  guides(color=guide_legend(nrow=2,byrow=TRUE),
         linetype=guide_legend(nrow=2,byrow=TRUE))
ggsave(file.path(output.path, "market_legend.pdf"), width = 11, height = 6, dpi = 300)






alp_logit <- alp_logit %>%
  mutate(` ` = "Demand\n   Maestas et al.",
         sh = prob, 
         wtp = pct_price_wfh)

alp_logit %>% 
  ggplot() + 
  geom_vline(xintercept = alp_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_vline(xintercept = alp_logit %>%
               filter(wtp <= -100*0.13 - 100*office_real_estate) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), linetype = "dotted", size = 1, color = "grey") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = alp_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection- office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -100*0.13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n   Maestas et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n   Maestas et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                alp_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                alp_logit %>%
                                  filter(wtp <= -100*0.13 - 100*office_real_estate) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(alp_logit %>%
                                                            filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                                                   wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(alp_logit %>%
                                                         filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                                                wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==max(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))),
                                expr(tilde(Q)["B"] == !!(round(alp_logit %>%
                                                                 filter(wtp <= -100*0.13 - 100*office_real_estate) %>%
                                                                 arrange(sh) %>% filter(sh==min(sh)) %>%
                                                                            mutate(sh=100*sh) %>%
                                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  guides(color = "none", shape = "none", linetype = "none", alpha = "none") + 
  #annotate("text", y = 5.5, x = 10, label = "D", size = 5) + 
  #annotate("text", y = 14*0.1068 + 0.4- 100*20/(52*40), x = 12, label = "Firm Cost", size = 4.8) + 
  labs(x = "Quantity of Remote Work (%)",
       y = "Price of Remote Work (%\U0394w)")
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_maestas_et_al.pdf"), width = 5.5, height = 5, dpi = 300)




wfh_lewandowski_logit <- wfh_lewandowski_logit %>%
  mutate(` ` = "Demand\n Lewandowski et al.",
         sh = prob, 
         wtp = wagegap)

wfh_lewandowski_logit %>%
  filter(wtp >= 100*(retailer_treatment - retailer_attrition - office_real_estate), 
         wtp <= 100*(retailer_treatment - retailer_attrition + retailer_selection - office_real_estate)) %>%
  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
  mutate(sh=100*sh) %>%
  pull(sh)

wfh_lewandowski_logit %>%
  filter(wtp >= 100*1.14/retailer_mu_wage) %>%
  arrange(sh) %>% filter(sh==max(sh)) %>%
  mutate(sh=100*sh) %>%
  pull(sh)


wfh_lewandowski_logit %>%
  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
  mutate(sh=100*sh) %>%
  pull(sh)

wfh_lewandowski_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp <= -13 - 100*office_real_estate) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), linetype = "dotted", size = 1, color = "grey") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = wfh_lewandowski_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                       wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                wfh_lewandowski_logit %>%
                                  filter(wtp <= -13 - 100*office_real_estate) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(wfh_lewandowski_logit %>%
                                                         filter(wtp <= 100*(retailer_treatment -office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==min(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))),
                                expr(tilde(Q)["Bloom et al."] == !!(round(wfh_lewandowski_logit %>%
                                                                            filter(wtp <= -13 - 100*office_real_estate) %>%
                                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                                            mutate(sh=100*sh) %>%
                                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  labs(y = expression(atop("Price of Remote Work", 100 %.% (w["On-Site"] - w["Remote"])/bar(w))), x = "Quantity of Remote Work (% Remote)") 
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_lewandowski_et_al.pdf"), width = 9, height = 6, dpi = 300)

wfh_lewandowski_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate))),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  labs(y = expression(atop("Price of Remote Work", 100 %.% (w["On-Site"] - w["Remote"])/bar(w))), x = "Quantity of Remote Work (% Remote)") 
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_lewandowski_et_al_slide1.pdf"), width = 8, height = 4.5, dpi = 300)

wfh_lewandowski_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate))),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(wfh_lewandowski_logit %>%
                                                         filter(wtp <= 100*(retailer_treatment -office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==min(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  labs(y = expression(atop("Price of Remote Work", 100 %.% (w["On-Site"] - w["Remote"])/bar(w))), x = "Quantity of Remote Work (% Remote)") 
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_lewandowski_et_al_slide2.pdf"), width = 8, height = 4.5, dpi = 300)


wfh_lewandowski_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = wfh_lewandowski_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                       wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate))),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(wfh_lewandowski_logit %>%
                                                         filter(wtp <= 100*(retailer_treatment -office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==min(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  labs(y = expression(atop("Price of Remote Work", 100 %.% (w["On-Site"] - w["Remote"])/bar(w))), x = "Quantity of Remote Work (% Remote)") 
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_lewandowski_et_al_slide3.pdf"), width = 8, height = 4.5, dpi = 300)


wfh_lewandowski_logit <- wfh_lewandowski_logit %>%
  mutate(` ` = "Demand\n Lewandowski et al.",
         sh = prob, 
         wtp = wagegap)


# DWL
(dollar_avg_dwl <- wfh_lewandowski_logit %>%
  filter(wtp >= 100*(retailer_treatment -  office_real_estate), 
         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
  arrange(sh) %>%
  mutate(diff = sh-lag(sh)) %>%
  summarise(sum(40*52*15.31/100*diff*(wagegap-100*(retailer_treatment -  office_real_estate)), na.rm=T)))

(sh_avg_dwl <- wfh_lewandowski_logit %>%
  filter(wtp >= 100*(retailer_treatment -  office_real_estate), 
         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
  arrange(sh) %>%
  mutate(diff = sh-lag(sh)) %>%
  summarise(sum(diff*(wagegap-100*(retailer_treatment -  office_real_estate)), na.rm=T)))

# total DWL for 1965 workers 
1965*dollar_avg_dwl

# dwl conditional on being among affected workers
sh_affected <- (sum(wfh_lewandowski_logit %>%
                      filter(wtp >= 100*(retailer_treatment -  office_real_estate), 
                             wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                      arrange(sh) %>%
                      mutate(diff = sh-lag(sh)) %>% pull(diff), na.rm=T))
dollar_avg_dwl/sh_affected
sh_avg_dwl/sh_affected
  
wfh_lewandowski_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_vline(xintercept = wfh_lewandowski_logit %>%
               filter(wtp <= -13 - 100*office_real_estate) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), linetype = "dotted", size = 1, color = "grey") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = wfh_lewandowski_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                wfh_lewandowski_logit %>%
                                  filter(wtp <= -13 - 100*office_real_estate) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(wfh_lewandowski_logit %>%
                                                         filter(wtp <= 100*(retailer_treatment -office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==min(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))),
                                expr(tilde(Q)["B"] == !!(round(wfh_lewandowski_logit %>%
                                                                            filter(wtp <= -13 - 100*office_real_estate) %>%
                                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                                            mutate(sh=100*sh) %>%
                                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
   labs(x = "Quantity of Remote Work (%)",
       y = "Price of Remote Work (%\U0394w)") +
  guides(color = "none", shape = "none", alpha = "none", linetype = "none")
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_lewandowski_et_al_square.pdf"), width = 5.5, height = 5, dpi = 300)



wfh_lewandowski_sales_logit <- wfh_lewandowski_sales_logit %>%
  mutate(` ` = "Demand\n   Lewandowski et al.",
         sh = prob, 
         wtp = wagegap)

wfh_lewandowski_sales_logit %>% 
  ggplot() + 
  geom_vline(xintercept = wfh_lewandowski_sales_logit %>%
               filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                      wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
               arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), size = 1,linetype = "dotted", color = "grey30") + 
  geom_vline(xintercept = wfh_lewandowski_sales_logit %>%
               filter(wtp <= -13 - 100*office_real_estate) %>%
               arrange(sh) %>% filter(sh==min(sh)) %>%
               mutate(sh=100*sh) %>%
               pull(sh), linetype = "dotted", size = 1, color = "grey") + 
  geom_hline(yintercept = 0, color = "grey80") + 
  geom_ribbon(data = wfh_lewandowski_sales_logit %>%
                filter(wtp >= 100*(retailer_treatment - office_real_estate), wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                arrange(sh),
              aes(ymin = 100*(retailer_treatment - office_real_estate),
                  x = 100*sh,
                  ymax = wtp),
              alpha = 0.5, fill = "red") + 
  geom_line(aes(y = wtp, x = 100*sh,
                color = ` `, linetype = ` `), size = 1.1) + 
  geom_hline(data = tibble(` ` = c("\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                           est = c(100*(retailer_treatment + retailer_selection - office_real_estate), 
                                   100*(retailer_treatment- office_real_estate), 
                                   -13- 100*office_real_estate)),
             aes(yintercept = est, color = ` `, linetype = ` `), size = 1.1) + 
  g15c_style + 
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.spacing.y = unit(1.0, 'cm')) +
  scale_color_manual(breaks = c("Demand\n   Lewandowski et al.",
                                "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                "\nBloom et al. Treatment\n   - Rent - Turnover"),
                     values = g15c_colors[c(1,2,4,6,7)]) + 
  scale_linetype_manual(breaks = c("Demand\n   Lewandowski et al.",
                                   "\nFirm Cost =\n   + Treatment\n   + Selection\n   - Rent - Turnover",
                                   "\nSocial Cost =\n   + Treatment\n   - Rent - Turnover",
                                   "\nBloom et al. Treatment\n   - Rent - Turnover"),
                        values = g15c_linetypes[c(1,1,1,2)]) + 
  scale_x_continuous(breaks = c(0, #6.8, 
                                wfh_lewandowski_sales_logit %>%
                                  filter(wtp >= 100*(retailer_treatment - office_real_estate), 
                                         wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                  arrange(sh) %>% filter(sh==min(sh) | sh==max(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh),
                                wfh_lewandowski_sales_logit %>%
                                  filter(wtp <= -13 - 100*office_real_estate) %>%
                                  arrange(sh) %>% filter(sh==min(sh)) %>%
                                  mutate(sh=100*sh) %>%
                                  pull(sh)),
                     labels = c(expression(0), # 
                                expr(tilde(Q) == !!(round(wfh_lewandowski_sales_logit %>%
                                                            filter(wtp <= 100*(retailer_treatment + retailer_selection - office_real_estate)) %>%
                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                            mutate(sh=100*sh) %>%
                                                            pull(sh)))),
                                expr(Q^"*" == !!(round(wfh_lewandowski_sales_logit %>%
                                                         filter(wtp <= 100*(retailer_treatment -office_real_estate)) %>%
                                                         arrange(sh) %>% filter(sh==min(sh)) %>%
                                                         mutate(sh=100*sh) %>%
                                                         pull(sh)))),
                                expr(tilde(Q)["B"] == !!(round(wfh_lewandowski_sales_logit %>%
                                                                            filter(wtp <= -13 - 100*office_real_estate) %>%
                                                                            arrange(sh) %>% filter(sh==min(sh)) %>%
                                                                            mutate(sh=100*sh) %>%
                                                                            pull(sh)))))) +
  scale_y_continuous(limits = c(-25, 25)) +
  guides(color = "none", shape = "none", alpha = "none", linetype = "none") +
  labs(x = "Quantity of Remote Work (%)",
       y = "Price of Remote Work (%\U0394w)") 
ggsave(file.path(output.path, "market_for_remote_work_with_real_estate_wfh_sales_lewandowski_et_al.pdf"), width = 5.5, height = 5, dpi = 300)

