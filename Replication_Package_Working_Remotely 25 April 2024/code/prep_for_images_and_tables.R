#====================================================#
#  Prepping to make figures and tables               #
#====================================================#
# Let the history size be up to 5000 lines
Sys.setenv(R_HISTSIZE = 5000)
Sys.getenv("R_HISTSIZE")

####========================== Libraries ==============================####
# ipumsr = helps with analyzing ipums data 
# ggplot2 = all the pretty plotting
# tidyverse = subsetting and such
# ggthemes = more control over how graphs look
# RColorBrewer = more colors
# stargazer = pretty tables, beautiful LaTeX regression tables!
# stringi, stringr = string manipulation
# lubridate = dates. And puns.
# readxl = read excel files
# xtable = exporting hand-constructed tables 
# lfe = fixed effects and clustered se
# ggrepel = move apart labels on ggplots
# scales = add commas to graphs
# boot = for bootstrapped standard errors
# effects = for estimating logit
# janitor = cleaning names, and tabyl
# margins = marginal effects for non-linear models
# beepr = allows you to use beep() to notify you when code is complete
# readstata13 = read stata data
# stats4 = run custom maximum likelihood
# modi = weighted quantiles
for (library_name in c("lfe", 
                       "cpt", "changepoint",   
                       "ggthemes", "ipumsr", "RColorBrewer", "stargazer",
                       "ggplot2", "lubridate", "stringi", "stringr", 
                       "tidyverse", "xtable", 
                       "ggrepel", 
                        "scales", "boot", 
                       "janitor", "margins", "beepr",
                       "readstata13", "stats4", "modi")) {
  library_name
  if (!require(library_name,character.only=TRUE)) {
    install.packages(library_name, character.only=TRUE)
  }
  library(library_name, character.only=TRUE)
}
options(xtable.floating = FALSE)
options(xtable.timestamp = "")
options(lfe.eps=1e-6)
# beep if there's an error
options(error = beep)

####============================= Settings & Themes ================================####
# Graphing Settings
options("scipen" =100, "digits" = 4) # override R's tendency to use scientific notation
# Style settings: color-blind-friendly and simple graphs
g15c_colors <- c("#56B4E9", #sky
                 "#D55E00", #vermillion
                 "#999999", #grey
                 "#0072B2", #sea blue
                 "#F0E442", #yellow
                 "#009E73", #greeny blueish
                 "#E69F00", #orange
                 "#CC79A7", #pinkish red   
                 "#000000", #black
                 "#9932CC", #darkorchid
                 "tomato1", 
                 "seagreen",
                 "red4",
                 "royalblue",
                 "palevioletred4"
)
g15c_linetypes <- c("solid", "dashed", "longdash", "dotted", "dotdash", "twodash",  "F1", "4C88C488", "12345678")
g15c_shapes <- c(16, 17, 18, 15, 1, 2, 5, 0, 8, 3)

theme_g15c <- function () { 
  theme_bw(base_size=15) %+replace% 
    theme(
      legend.position="bottom",
      #axis.title.x=element_text(size = 0),
      #legend.title = element_text(face="plain"),
      #legend.title=element_blank(),
      legend.text=element_text(size=13),
      axis.text=element_text(size=13),
      #axis.title=element_text(size=15,face="bold"),
      axis.line = element_line(colour = "grey80"),
      panel.grid.major.x = element_line(colour = "#F7F7F7"),
      panel.grid.major.y = element_line(colour = "#F7F7F7"),
      strip.text = element_text(size = 15, face = "plain"),
      plot.title = element_text(hjust = 0.5, face="bold"),
      panel.border = element_blank(),
      legend.key.width = unit(2, 'cm'),
      strip.background = element_rect(color="white", fill="white", size=1.5, linetype="solid")
    )
}

g15c_style <- list(theme_g15c(), 
                   scale_color_manual(values = g15c_colors), 
                   scale_fill_manual(values = g15c_colors), 
                   scale_shape_manual(values = g15c_shapes), 
                   scale_linetype_manual(values = g15c_linetypes),
                   scale_y_continuous(labels = function(x) format(x, big.mark = ",",
                                                                  scientific = FALSE))) 

theme_g15c_big <- function () { 
  theme_bw(base_size=25) %+replace% 
    theme(
      legend.position="bottom",
      #legend.title=element_blank(),
      legend.text=element_text(size=20),
      axis.text=element_text(size=20),
      #axis.title=element_text(size=15,face="bold"),
      axis.line = element_line(colour = "grey80"),
      panel.grid.major.x = element_line(colour = "#F7F7F7"),
      panel.grid.major.y = element_line(colour = "#F7F7F7"),
      strip.text = element_text(size = 20, face = "plain"),
      plot.title = element_text(hjust = 0.5, face="bold"),
      panel.border = element_blank(),
      legend.key.width = unit(2, 'cm'),
      strip.background = element_rect(color="white", fill="white", size=1.5, linetype="solid")
    )
}

g15c_style_big <- list(theme_g15c_big(), 
                       scale_color_manual(values = g15c_colors), 
                       scale_fill_manual(values = g15c_colors), 
                       scale_shape_manual(values = g15c_shapes), 
                       scale_linetype_manual(values = g15c_linetypes),
                       scale_y_continuous(labels = function(x) format(x, big.mark = ",",
                                                                      scientific = FALSE))) 

####============================= Factor Grid lines: annotate ================================####

ann_y <- annotate("segment", x=-Inf, xend= -Inf, y=-Inf, yend= Inf, colour = "grey80") 
ann_x <- annotate("segment", x=-Inf, xend=  Inf, y=-Inf, yend= -Inf, colour = "grey80") 
ann_x_date <- annotate("segment", x=as.Date(-Inf, origin="2020-01-01"), xend= as.Date( Inf, origin="2020-01-01"), y=-Inf, yend= -Inf, colour = "grey80") 
ann_y_date <- annotate("segment", x=as.Date(-Inf, origin="2020-01-01"), xend= as.Date(-Inf, origin="2020-01-01"), y=-Inf, yend= Inf, colour = "grey80") 

####============================= Setting NAs ================================####

# set so always see NAs if they exist
table = function (..., useNA = 'ifany') base::table(..., useNA = useNA)



#### Utility Functions ####
stars <- function(fit) {
  pval <- coef(summary(fit))[1,4]
  if(pval <= 0.01) {
    return("***")
  } else if(pval <= 0.05) {
    return("**")
  } else if(pval <= 0.1) {
    return("*")
  } else {
    return("")
  }
}

summarise_fit <- function(fit, fit_type) {
  if(length(coef(summary(fit))[,1]) == 1) {
    return(tibble(coef = coef(summary(fit))[,1],
                  se = coef(summary(fit))[,2],
                  pval = coef(summary(fit))[,4],
                  fit_type = fit_type,
                  input = rownames(coef(summary(fit))),
                  stars = case_when(coef(summary(fit))[,4] <= 0.01 ~ "***",
                                    coef(summary(fit))[,4] <= 0.05 ~ "**",
                                    coef(summary(fit))[,4] <= 0.1 ~ "*",
                                    T  ~ ""),
                  N = fit$N,
                  res_line1 = sprintf("%2.3f%s", coef, stars),
                  res_line2 = sprintf("(%2.3f)", se))) 
  } else {
    return(tibble(coef = coef(summary(fit))[,1],
                  se = coef(summary(fit))[,2],
                  pval = coef(summary(fit))[,4],
                  fit_type = fit_type,
                  input = names(coef(summary(fit))[,1]),
                  stars = case_when(coef(summary(fit))[,4] <= 0.01 ~ "***",
                                    coef(summary(fit))[,4] <= 0.05 ~ "**",
                                    coef(summary(fit))[,4] <= 0.1 ~ "*",
                                    T  ~ ""),
                  N = fit$N,
                  res_line1 = sprintf("%2.3f%s", coef, stars),
                  res_line2 = sprintf("(%2.3f)", se),
                  tab_line1 = sprintf(paste0("%2.3f","$^{","%s", "}$"),coef, stars)) )  
  }
}


summarise_fit_2d <- function(fit, fit_type="") {
  if(length(coef(summary(fit))[,1]) == 1) {
    return(tibble(coef = coef(summary(fit))[,1],
                  se = coef(summary(fit))[,2],
                  pval = coef(summary(fit))[,4],
                  fit_type = fit_type,
                  input = rownames(coef(summary(fit))),
                  stars = case_when(coef(summary(fit))[,4] <= 0.01 ~ "***",
                                    coef(summary(fit))[,4] <= 0.05 ~ "**",
                                    coef(summary(fit))[,4] <= 0.1 ~ "*",
                                    T  ~ ""),
                  N = fit$N,
                  res_line1 = sprintf("%2.2f%s", coef, stars),
                  res_line2 = sprintf("(%2.2f)", se))) 
  } else {
    return(tibble(coef = coef(summary(fit))[,1],
                  se = coef(summary(fit))[,2],
                  pval = coef(summary(fit))[,4],
                  fit_type = fit_type,
                  input = names(coef(summary(fit))[,1]),
                  stars = case_when(coef(summary(fit))[,4] <= 0.01 ~ "***",
                                    coef(summary(fit))[,4] <= 0.05 ~ "**",
                                    coef(summary(fit))[,4] <= 0.1 ~ "*",
                                    T  ~ ""),
                  N = fit$N,
                  res_line1 = sprintf("%2.2f%s", coef, stars),
                  res_line2 = sprintf("(%2.2f)", se),
                  tab_line1 = sprintf(paste0("%2.2f","$^{","%s", "}$"),coef, stars)) )  
  }
}




#### Fix a stargazer issue for R >= 4.2 ####
## Quick fix for stargazer <= 5.2.3 is.na() issue with long model names in R >= 4.2
# Unload stargazer if loaded
detach("package:stargazer",unload=T)
# Delete it
remove.packages("stargazer")
# Download the source
download.file("https://cran.r-project.org/src/contrib/stargazer_5.2.3.tar.gz", destfile = "stargazer_5.2.3.tar.gz")
# Unpack
untar("stargazer_5.2.3.tar.gz")
# Read the sourcefile with .inside.bracket fun
stargazer_src <- readLines("stargazer/R/stargazer-internal.R")
# Move the length check 5 lines up so it precedes is.na(.)
stargazer_src[1990] <- stargazer_src[1995]
stargazer_src[1995] <- ""
# Save back
writeLines(stargazer_src, con="stargazer/R/stargazer-internal.R")
# Compile and install the patched package
install.packages("stargazer", repos = NULL, type="source")
library(stargazer)


