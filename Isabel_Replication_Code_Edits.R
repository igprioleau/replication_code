#GOV2020 Partial Draft Replication File#
#Rebuilding after the Shock#
#Marysol Fernandez Harvey, Josh Fording, Tianhao Wu#
#Code author: Josh Fording (jfording@g.harvard.edu)#
#Last updated: October 28, 2025#


####SETUP####

######load packages######
library(haven)
library(tidyverse)
library(sandwich)
library(magrittr)
library(patchwork)
library(marginaleffects)
library(stargazer)
library(ggplot2)

######set working directory######
setwd()

######load data######
replication_data <- read_dta("job_inc_prot_data_fs.dta")
informality_data <- read.csv("SDG_0831_informality.csv")
countrycodes_data <- read.csv("ISO country codes.csv")



####DATA CLEANING AND PROCESSING####

######Clean informality data######

#filter everything out except the total informality rate across sexes and industries, 
#remove variable that tells which Sustainable Development Goal the measure is associated with, 
#rename variables, clean country names

informality_data %<>%
  filter(sex.label=="Total",
         classif1.label=="Economic activity (Aggregate): Total") %>%
  select(-indicator.label)

names(informality_data)[1] <- "country"

informality_data %<>%
  rename(inf_emp_year=time,
         inf_emp=obs_value) %>%
  mutate(country=case_when(str_ends(country, "d'Ivoire") ~ "Cote d'Ivoire",
                            str_ends(country, "rkiye") ~ "Turkiye",
                            country=="United Kingdom of Great Britain and Northern Ireland" ~ "United Kingdom",
                            .default=country))


#create version with most recent pre-2020 value for each country
informality_pre2020 <- informality_data %>%
  filter(inf_emp_year<2020) %>%
  group_by(country) %>%
  slice_max(inf_emp_year) %>%
  ungroup() %>%
  select(c(country, inf_emp_year, inf_emp))



######Merge informality data with country codes######

#clean country codes data
names(countrycodes_data)[1] <- "country"

countrycodes_data %<>%
  rename(country_code=Alpha.3.code) %>%
  select(c(country, country_code))

#merge informality data with ISO country codes
informality_pre2020_wccode <- left_join(informality_pre2020, 
                                        countrycodes_data, 
                                        by="country") 

#fill in values for countries that didn't match
informality_pre2020_wccode %<>%
  mutate(country_code=case_match(country,
                                 "Bahamas" ~ "BHS",
                                 "Comoros" ~ "COM",
                                 "Congo" ~ "COG",
                                 "Congo, Democratic Republic of the" ~ "COD",
                                 "Cook Islands" ~ "COK",
                                 "Cote d'Ivoire" ~ "CIV",
                                 "Dominican Republic" ~ "DOM",
                                 "Gambia" ~ "GMB",
                                 "Lao People's Democratic Republic" ~ "LAO",
                                 "Marshall Islands" ~ "MHL",
                                 "Netherlands" ~ "NLD",
                                 "Niger" ~ "NER",
                                 "Occupied Palestinian Territory" ~ "PSE",
                                 "Republic of Korea" ~ "KOR",
                                 "Republic of Moldova" ~ "MDA",
                                 "Russian Federation" ~ "RUS",
                                 "Sudan" ~ "SDN",
                                 "Tanzania, United Republic of" ~ "TZA",
                                 "Turkiye" ~ "TUR",
                                 "United Kingdom" ~ "GBR",
                                 .default=country_code))

######Merge informality data with replication dataset######

#merge with replication data
newdata <- full_join(informality_pre2020_wccode,
                     replication_data,
                     by="country_code")

#fill in missing values for countries that didn't match
newdata %<>%
  mutate(country=case_match(country_code,
                            "AFG" ~ "Afghanistan",
                            "ALB" ~ "Albania",
                            "ARE" ~ "United Arab Emirates",
                            "AUS" ~ "Australia",
                            "AZE" ~ "Azerbaijan",
                            "BHR" ~ "Bahrain",
                            "BTN" ~ "Bhutan",
                            "CAF" ~ "Central African Republic",
                            "CAN" ~ "Canada",
                            "CHN" ~ "China",
                            "DEU" ~ "Germany",
                            "DMA" ~ "Dominica",
                            "DZA" ~ "Algeria",
                            "ERI" ~ "Eritrea",
                            "ETH" ~ "Ethiopia",
                            "GAB" ~ "Gabon",
                            "GNQ" ~ "Equatorial Guinea",
                            "HKG" ~ "Hong Kong",
                            "IRN" ~ "Iran",
                            "IRQ" ~ "Iraq",
                            "ISR" ~ "Israel",
                            "JPN" ~ "Japan",
                            "KAZ" ~ "Kazakhstan",
                            "MAR" ~ "Morocco",
                            "MNE" ~ "Montenegro",
                            "MYS" ~ "Malaysia",
                            "NGA" ~ "Nigeria",
                            "NZL" ~ "New Zealand",
                            "PHL" ~ "Philippines",
                            "QAT" ~ "Qatar",
                            "ROU" ~ "Romania",
                            "SAU" ~ "Saudi Arabia",
                            "SGP" ~ "Singapore",
                            "SSD" ~ "South Sudan",
                            "STP" ~ "Sao Tome and Principe",
                            "SYR" ~ "Syria",
                            "TTO" ~ "Trinidad and Tobago",
                            "UKR" ~ "Ukraine",
                            "USA" ~ "United States of America",
                            "UZB" ~ "Uzbekistan",
                            .default=country))

######Create additional analysis variables######

newdata %<>%
  mutate(inf_emp2=inf_emp*inf_emp,
         lpcgdp_ppp_2019_2=lpcgdp_ppp_2019*lpcgdp_ppp_2019,
         incspratio=sh_pincome_gdp2019/share_sp_gdp2019,
         inctotratio=sh_pincome_gdp2019/totexp_gdp2019,
         empltotratio=sh_piempl_gdp2019/totexp_gdp2019,
         nonSP_gdp2019=totexp_gdp2019-share_sp_gdp2019)


####ANALYSES####

######Figure 1######

#run regressions

  #income protection as share of social protection budget
reg_incspratio_infemp <- lm(incspratio ~ inf_emp +
                              inf_emp2 +
                              total_deaths_per_million +
                              polcomp,
                            data=newdata %>%
                              filter(polcomp>0,
                                     !is.na(totexp_gdp2019)))

  #income protection as share of total COVID stimulus
reg_inctotratio_infemp <- lm(inctotratio ~ inf_emp +
                               inf_emp2 +
                               total_deaths_per_million +
                               polcomp,
                             data=newdata %>%
                               filter(polcomp>0))

  #employment protection as share of total COVID stimulus
reg_empltotratio_infemp <- lm(empltotratio ~ inf_emp +
                                inf_emp2 +
                                total_deaths_per_million +
                                polcomp,
                              data=newdata %>%
                                filter(polcomp>0))

#extract predicted values from models for figure
incspratio_pred <- predictions(reg_incspratio_infemp, vcov="HC3") 

inctotratio_pred <- predictions(reg_inctotratio_infemp, vcov="HC3") %>%
  mutate(policy="Income Protection")

empltotratio_pred <- predictions(reg_empltotratio_infemp, vcov="HC3") %>%
  mutate(policy="Employment Protection")

#combine inctotratio and empltotratio predicted values
graph2data <- rbind(inctotratio_pred, empltotratio_pred)

#create strategy graph
graph1 <- ggplot(incspratio_pred, aes(inf_emp, estimate*100)) +
  geom_line(color="tan4") +
  geom_ribbon(aes(ymin=conf.low*100, ymax=conf.high*100), alpha=.2, color=NA, fill="tan4") +
  theme_bw() +
  labs(title="COVID Social Protection Strategy",
       y="Predicted % of COVID Social Protection Package",
       x="Informal Employment (% of working-age population)\n(n=103)") +
  theme(plot.title=element_text(hjust=0.5))

#create expenditures graph
graph2 <- ggplot(graph2data, aes(inf_emp, estimate*100, color=policy, fill=policy)) +
  geom_line() +
  geom_ribbon(aes(ymin=conf.low*100, ymax=conf.high*100), alpha=.2, color=NA) +
  theme_bw() +
  scale_color_manual(values=c("Employment Protection"="steelblue4",
                              "Income Protection"="tan4")) +
  scale_fill_manual(values=c("Employment Protection"="steelblue4",
                             "Income Protection"="tan4")) +
  labs(title="COVID Social Protection Expenditures",
       y="Predicted % of Total COVID Stimulus Package",
       x="Informal Employment (% of working-age population)\n(n=100)",
       color="Policy Type",
       fill="Policy Type") +
  theme(plot.title=element_text(hjust=0.5))

#combine the two into a single figure
figure1 <-
  (graph1 | graph2) +
  plot_annotation(
    title = "COVID Social Protection Strategy and Expenditures by Informal Employment",
    caption = "Predicted percentages are from OLS models with the following independent variables:
    informal employment, informal employment squared, COVID death rate, and political 
    competitiveness. We plot estimates and 95% confidence intervals using robust standard 
    errors (HC3). We do not model the percentage of the COVID social protection budget spent 
    on employment protection because it is the inverse of the percentage spent on income protection.",
    theme=theme(plot.title=element_text(hjust=0.5,
                                        face="bold",
                                        size=18))
  )

######Table 1######

#GDP loss, all countries
  
  #run model
gdploss_reg_allcountries <- lm(dif21f_21 ~ sh_pincome_gdp2019 +
                                 sh_piempl_gdp2019 +
                                 nonSP_gdp2019 +
                                 lpcgdp_ppp_2019 +
                                 lpcgdp_ppp_2019_2 +
                                 last_svcs_gdp +
                                 infout_DGE,
                               data=newdata)
  #check results
summary(gdploss_reg_allcountries)
nobs(gdploss_reg_allcountries)
coeftest(gdploss_reg_allcountries, vcov=vcovHC(gdploss_reg_allcountries, type="HC3"))

  #create robust SEs, t-values, p-values for table
gdploss_reg_allcountries_robustse <- sqrt(diag(vcovHC(gdploss_reg_allcountries, type="HC3")))
gdploss_reg_allcountries_robustt <- coef(gdploss_reg_allcountries) / gdploss_reg_allcountries_robustse
gdploss_reg_allcountries_robustp <- 2 * pt(abs(gdploss_reg_allcountries_robustt), 
                                           df = gdploss_reg_allcountries$df.residual, lower.tail = FALSE)

#GDP loss, high-income only

  #run model
gdploss_reg_highincome <- lm(dif21f_21 ~ sh_pincome_gdp2019 +
                               sh_piempl_gdp2019 +
                               nonSP_gdp2019 +
                               lpcgdp_ppp_2019 +
                               lpcgdp_ppp_2019_2 +
                               last_svcs_gdp +
                               infout_DGE,
                             data=newdata %>%
                               filter(Incomegroup=="High income"))

  #check results
summary(gdploss_reg_highincome)
nobs(gdploss_reg_highincome)
coeftest(gdploss_reg_highincome, vcov=vcovHC(gdploss_reg_highincome, type="HC3"))

  #create robust SEs, t-values, p-values for table
gdploss_reg_highincome_robustse <- sqrt(diag(vcovHC(gdploss_reg_highincome, type="HC3")))
gdploss_reg_highincome_robustt <- coef(gdploss_reg_highincome) / gdploss_reg_highincome_robustse
gdploss_reg_highincome_robustp <- 2 * pt(abs(gdploss_reg_highincome_robustt), 
                                         df = gdploss_reg_highincome$df.residual, lower.tail = FALSE)

#GDP loss, non-high-income only
  
  #run model
gdploss_reg_nonhighincome <- lm(dif21f_21 ~ sh_pincome_gdp2019 +
                                  sh_piempl_gdp2019 +
                                  nonSP_gdp2019 +
                                  lpcgdp_ppp_2019 +
                                  lpcgdp_ppp_2019_2 +
                                  last_svcs_gdp +
                                  infout_DGE,
                                data=newdata %>%
                                  filter(Incomegroup!="High income"))

  #check results
summary(gdploss_reg_nonhighincome)
nobs(gdploss_reg_nonhighincome)
coeftest(gdploss_reg_nonhighincome, vcov=vcovHC(gdploss_reg_nonhighincome, type="HC3"))

  #create robust SEs, t-values, p-values for table
gdploss_reg_nonhighincome_robustse <- sqrt(diag(vcovHC(gdploss_reg_nonhighincome, type="HC3")))
gdploss_reg_nonhighincome_robustt <- coef(gdploss_reg_nonhighincome) / gdploss_reg_nonhighincome_robustse
gdploss_reg_nonhighincome_robustp <- 2 * pt(abs(gdploss_reg_nonhighincome_robustt), 
                                            df = gdploss_reg_nonhighincome$df.residual, lower.tail = FALSE)

  #create regression table
stargazer(gdploss_reg_allcountries,
          gdploss_reg_highincome,
          gdploss_reg_nonhighincome,
          title="Effects of Income and Employment Protection on Change in GDP from COVID",
          style="apsr",
          covariate.labels=c("Income protection expenditure (percent of GDP)",
                             "Job protection expenditure (percent of GDP)",
                             "Non-SP response expenditure (percent of GDP)",
                             "GDP per capita, 2019 (log)",
                             "GDP per capita, 2019 (log) (squared)",
                             "Share of services sector (percent of GDP)",
                             "Share of informal output (percent of GDP)"),
          column.labels=c("All countries",
                          "High-income only",
                          "Low- and middle-income only"),
          se=list(gdploss_reg_allcountries_robustse,
                  gdploss_reg_highincome_robustse,
                  gdploss_reg_nonhighincome_robustse),
          p=list(gdploss_reg_allcountries_robustp,
                 gdploss_reg_highincome_robustp,
                 gdploss_reg_nonhighincome_robustp),
          keep.stat=c("n", "rsq"))


######Table 2######

#Poverty, all countries

  #run model
poverty_reg_allcountries <- lm(dif_rate55_20f ~ sh_pincome_gdp2019 +
                                 sh_piempl_gdp2019 +
                                 nonSP_gdp2019 +
                                 lpcgdp_ppp_2019 +
                                 lpcgdp_ppp_2019_2 +
                                 last_svcs_gdp +
                                 infout_DGE,
                               data=newdata)

  #check results
summary(poverty_reg_allcountries)
nobs(poverty_reg_allcountries)
coeftest(poverty_reg_allcountries, vcov=vcovHC(poverty_reg_allcountries, type="HC3"))

  #create robust SEs, t-values, p-values for table
poverty_reg_allcountries_robustse <- sqrt(diag(vcovHC(poverty_reg_allcountries, type="HC3")))
poverty_reg_allcountries_robustt <- coef(poverty_reg_allcountries) / poverty_reg_allcountries_robustse
poverty_reg_allcountries_robustp <- 2 * pt(abs(poverty_reg_allcountries_robustt), 
                                           df = poverty_reg_allcountries$df.residual, lower.tail = FALSE)

#Poverty, high-income only

  #run model
poverty_reg_highincome <- lm(dif_rate55_20f ~ sh_pincome_gdp2019 +
                               sh_piempl_gdp2019 +
                               nonSP_gdp2019 +
                               lpcgdp_ppp_2019 +
                               lpcgdp_ppp_2019_2 +
                               last_svcs_gdp +
                               infout_DGE,
                             data=newdata %>%
                               filter(Incomegroup=="High income"))

  #check results
summary(poverty_reg_highincome)
nobs(poverty_reg_highincome)
coeftest(poverty_reg_highincome, vcov=vcovHC(poverty_reg_highincome, type="HC3"))
  
  #create robust SEs, t-values, p-values for table
poverty_reg_highincome_robustse <- sqrt(diag(vcovHC(poverty_reg_highincome, type="HC3")))
poverty_reg_highincome_robustt <- coef(poverty_reg_highincome) / poverty_reg_highincome_robustse
poverty_reg_highincome_robustp <- 2 * pt(abs(poverty_reg_highincome_robustt), 
                                         df = poverty_reg_highincome$df.residual, lower.tail = FALSE)

#Poverty, non-high-income only

  #run model
poverty_reg_nonhighincome <- lm(dif_rate55_20f ~ sh_pincome_gdp2019 +
                                  sh_piempl_gdp2019 +
                                  nonSP_gdp2019 +
                                  lpcgdp_ppp_2019 +
                                  lpcgdp_ppp_2019_2 +
                                  last_svcs_gdp +
                                  infout_DGE,
                                data=newdata %>%
                                  filter(Incomegroup!="High income"))

  #check results
summary(poverty_reg_nonhighincome)
nobs(poverty_reg_nonhighincome)
coeftest(poverty_reg_nonhighincome, vcov=vcovHC(poverty_reg_nonhighincome, type="HC3"))

  #create robust SEs, t-values, p-values for table
poverty_reg_nonhighincome_robustse <- sqrt(diag(vcovHC(poverty_reg_nonhighincome, type="HC3")))
poverty_reg_nonhighincome_robustt <- coef(poverty_reg_nonhighincome) / poverty_reg_nonhighincome_robustse
poverty_reg_nonhighincome_robustp <- 2 * pt(abs(poverty_reg_nonhighincome_robustt), 
                                            df = poverty_reg_nonhighincome$df.residual, lower.tail = FALSE)

  #create table
stargazer(poverty_reg_allcountries,
          poverty_reg_highincome,
          poverty_reg_nonhighincome,
          title="Effects of Income and Employment Protection on Change in Poverty from COVID",
          style="apsr",
          covariate.labels=c("Income protection expenditure (percent of GDP)",
                             "Job protection expenditure (percent of GDP)",
                             "Non-SP response expenditure (percent of GDP)",
                             "GDP per capita, 2019 (log)",
                             "GDP per capita, 2019 (log) (squared)",
                             "Share of services sector (percent of GDP)",
                             "Share of informal output (percent of GDP)"),
          column.labels=c("All countries",
                          "High-income only",
                          "Low- and middle-income only"),
          se=list(poverty_reg_allcountries_robustse,
                  poverty_reg_highincome_robustse,
                  poverty_reg_nonhighincome_robustse),
          p=list(poverty_reg_allcountries_robustp,
                 poverty_reg_highincome_robustp,
                 poverty_reg_nonhighincome_robustp),
          keep.stat=c("n", "rsq"))




#ISABEL'S ADDITIONS

library(ggrepel)

#country labels (too cluttered! but interesting nonetheless)
country_labels_plot <- ggplot(graph2data, aes(x = inf_emp, y = estimate * 100, color = policy)) +
  geom_text_repel(aes(label = country_code), size = 3, max.overlaps = 60) +
  theme_bw() +
  scale_color_manual(values = c("Employment Protection" = "steelblue4",
                                "Income Protection" = "tan4")) +
  labs(
    title = "COVID Social Protection Expenditures (by Country)",
    y = "Predicted % of Total COVID Stimulus Package",
    x = "Informal Employment (% of working-age population)\n(n=100)",
    color = "Policy Type") +
  theme(plot.title = element_text(hjust = 0.5))

#make income groups a factor
newgraph2data <- graph2data

newgraph2data$Incomegroup <- factor(
  newgraph2data$Incomegroup,
  levels = c(
    "Low income", "Lower middle income", "Upper middle income", "High income"))

#income groups
income_groups_plot <- ggplot() +
  geom_ribbon(
    data = newgraph2data,
    aes(x = inf_emp, ymin = conf.low*100, ymax = conf.high*100, fill = policy),
    alpha = 0.2, color = NA) +
  geom_line(
    data = newgraph2data,
    aes(x = inf_emp, y = estimate*100, color = policy),
    linewidth = 1) +
  geom_point(
    data = newgraph2data,
    aes(x = inf_emp, y = estimate*100, color = Incomegroup),
    size = 2.5, alpha = 0.8) +
  scale_color_manual(
    values = c("Low income" = "#006d2c",
               "Lower middle income" = "#66c2a4",
               "Upper middle income" = "#9e9ac8",
               "High income" = "#54278f")) +
  scale_fill_manual(
    values = c("Employment Protection" = "steelblue4",
               "Income Protection" = "tan4")) +
  
  labs(
    title = "COVID Social Protection Expenditures",
    y = "Predicted % of Total COVID Stimulus Package",
    x = "Informal Employment (% of working-age population)\n(n=100)",
    color = "Income Group",
    fill = "Policy Type") +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5))










