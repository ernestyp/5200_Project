library(dplyr)
library(lubridate)
library(tidyr)

master <- read.csv("master_1983to2019.csv")
locfilter <- master %>% filter(!state_abb %in% c("AK", "HI", "DC"))
meanfatalstate<- locfilter %>% group_by(year) %>% summarise(mean_fatal = mean(fatal), na.rm = TRUE)
meanfatalstateyear<- mean(meanfatalstate$mean_fatal)
meanfatalstateyearsd <- sd(locfilter$fatal)
meanfatalstateyearmin <- min(locfilter$fatal)
meanfatalstateyearmax <- max(locfilter$fatal)



CPI <- read.csv("CPIAUCSL.csv")
CPI <- CPI %>% mutate(yearCPI = year(observation_date))
yearlyCPI <- CPI %>% group_by(yearCPI) %>% summarise(mean_CPI = mean(CPIAUCSL, na.rm = TRUE))

base_cpi <- yearlyCPI$mean_CPI[yearlyCPI$yearCPI == 2019]

locfilter <- locfilter %>%
  mutate(
    gastax = if_else(
      state_abb == "DE" & year == 2011,
      23,
      gastax
    )
  )

locfilter <- locfilter %>%
  left_join(yearlyCPI, by = c("year" = "yearCPI")) %>%
  mutate(CPIadj = gastax * (base_cpi / mean_CPI))



print(mean(locfilter$CPIadj))
print(sd(locfilter$CPIadj))
print(min(locfilter$CPIadj))
print(max(locfilter$CPIadj))


popdata <- read.csv("annual.csv")
popdata <- popdata %>% mutate(popyear = year(observation_date))
popdata_long <- popdata %>%
  pivot_longer(
    cols = ends_with("POP"),
    names_to = "state_abb",
    values_to = "population"
  ) %>%
  mutate(
    state_abb = sub("POP$", "", state_abb)
  ) %>%
  rename(year = popyear) %>%
  select(year, state_abb, population)




locfilter <- locfilter %>%
  left_join(
    popdata_long,
    by = c("year", "state_abb")
  )

locfilter <- locfilter %>%
  mutate(
    fatal_per_100k = (fatal / (population * 1000)) * 100000
  )

print(mean(locfilter$fatal_per_100k, na.rm = TRUE))
print(sd(locfilter$fatal_per_100k, na.rm = TRUE))
print(min(locfilter$fatal_per_100k, na.rm = TRUE))
print(max(locfilter$fatal_per_100k, na.rm = TRUE))


locfilter <- locfilter %>%
  mutate(
    fatal_per_100miles = (fatal / vmt_total) * 100
  )

print(mean(locfilter$fatal_per_100miles, na.rm = TRUE))
print(sd(locfilter$fatal_per_100miles, na.rm = TRUE))
print(min(locfilter$fatal_per_100miles, na.rm = TRUE))
print(max(locfilter$fatal_per_100miles, na.rm = TRUE))





table1 <- data.frame(
  
  Mean = c(meanfatalstateyear, mean(locfilter$fatal_per_100k, na.rm = TRUE), mean(locfilter$fatal_per_100miles, na.rm = TRUE), mean(locfilter$CPIadj), mean(locfilter$unemprate)),
  SD = c(meanfatalstateyearsd, sd(locfilter$fatal_per_100k, na.rm = TRUE), sd(locfilter$fatal_per_100miles, na.rm = TRUE), sd(locfilter$CPIadj), sd(locfilter$unemprate)),
  Min = c(meanfatalstateyearmin, min(locfilter$fatal_per_100k, na.rm = TRUE), min(locfilter$fatal_per_100miles, na.rm = TRUE), min(locfilter$CPIadj), min(locfilter$unemprate)),
  Max = c(meanfatalstateyearmax, max(locfilter$fatal_per_100k, na.rm = TRUE), max(locfilter$fatal_per_100miles, na.rm = TRUE), max(locfilter$CPIadj), max(locfilter$unemprate)),
  row.names = c("Mean Fatalities", "Deaths per 100,000 residents", "Deaths per 100 million miles", "State gas tax (2019 cents/gallon)", "Unemployment rate (%)")
)
print(table1, print.gap = 4)












locfilter <- locfilter %>%
  mutate(
    region = case_when(
      state_abb %in% c(
        "CT", "ME", "MA", "NH", "RI", "VT",
        "NJ", "NY", "PA"
      ) ~ "Northeast",
      
      state_abb %in% c(
        "IL", "IN", "MI", "OH", "WI",
        "IA", "KS", "MN", "MO", "NE",
        "ND", "SD"
      ) ~ "Midwest",
      
      state_abb %in% c(
        "DE", "FL", "GA", "MD", "NC",
        "SC", "VA", "DC", "WV",
        "AL", "KY", "MS", "TN",
        "AR", "LA", "OK", "TX"
      ) ~ "South",
      
      state_abb %in% c(
        "AZ", "CO", "ID", "MT", "NV",
        "NM", "UT", "WY",
        "CA", "OR", "WA"
      ) ~ "West",
      
      TRUE ~ NA_character_
    )
  )

locfilter <- locfilter %>%
  mutate(
    log_fatal_rate = log(fatal_per_100k),
    
    tax10 = CPIadj / 10,
    
    unemployment_centered = unemprate - 6,
    
    tax_centered = tax10 - 3,
    
    tax_unemployment = tax_centered * unemployment_centered,
    
    year_trend = year - 1983,
    
    state_abb = factor(state_abb),
    region = factor(region),
    year_factor = factor(year)
  )


model <- lm(
  log_fatal_rate ~
    tax10 +
    unemployment_centered +
    tax_unemployment +
    age +
    secondary +
    adj_primary +
    adj_secondary_primary +
    speed65 +
    speed70 +
    mlda21 +
    bac8 +
    state_abb +
    region:year_factor +
    state_abb:year_trend,
  data = locfilter
)

modelsum <- summary(model)
coef(summary(model))[c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
  
), ]


library("sandwich")
se_statecluster = sqrt(diag(vcovCL(model,
                         cluster = ~state,
                         type = "HC1")));

variables = c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
)
results = data.frame(
  Estimate = coef(model)[variables],
  Clustered_SE = se_statecluster[variables],
  
  row.names = variables
)
results$t_val = results$Estimate/results$Clustered_SE
results$p_value = 2 * pt(-abs(results$t_val), df = 47)
results = results %>% mutate("95% lower" = Estimate - qt(0.975, df = 47)*Clustered_SE, "95% upper" = Estimate + qt(0.975, df = 47)*Clustered_SE)

print(results)





#For 4% unemployment
locfilter <- locfilter %>%
  mutate(
    log_fatal_rate = log(fatal_per_100k),
    
    tax10 = CPIadj / 10,
    
    unemployment_centered = unemprate - 4,
    
    tax_centered = tax10 - 3,
    
    tax_unemployment = tax_centered * unemployment_centered,
    
    year_trend = year - 1983,
    
    state_abb = factor(state_abb),
    region = factor(region),
    year_factor = factor(year)
  )


model <- lm(
  log_fatal_rate ~
    tax10 +
    unemployment_centered +
    tax_unemployment +
    age +
    secondary +
    adj_primary +
    adj_secondary_primary +
    speed65 +
    speed70 +
    mlda21 +
    bac8 +
    state_abb +
    region:year_factor +
    state_abb:year_trend,
  data = locfilter
)

modelsum <- summary(model)
coef(summary(model))[c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
  
), ]


library("sandwich")
se_statecluster = sqrt(diag(vcovCL(model,
                                   cluster = ~state,
                                   type = "HC1")));

variables = c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
)
results = data.frame(
  Estimate = coef(model)[variables],
  Clustered_SE = se_statecluster[variables],
  
  row.names = variables
)
results$t_val = results$Estimate/results$Clustered_SE
results$p_value = 2 * pt(-abs(results$t_val), df = 47)
results = results %>% mutate("95% lower" = Estimate - qt(0.975, df = 47)*Clustered_SE, "95% upper" = Estimate + qt(0.975, df = 47)*Clustered_SE)

print(results)













#For 8% unemployment
locfilter <- locfilter %>%
  mutate(
    log_fatal_rate = log(fatal_per_100k),
    
    tax10 = CPIadj / 10,
    
    unemployment_centered = unemprate - 8,
    
    tax_centered = tax10 - 3,
    
    tax_unemployment = tax_centered * unemployment_centered,
    
    year_trend = year - 1983,
    
    state_abb = factor(state_abb),
    region = factor(region),
    year_factor = factor(year)
  )


model <- lm(
  log_fatal_rate ~
    tax10 +
    unemployment_centered +
    tax_unemployment +
    age +
    secondary +
    adj_primary +
    adj_secondary_primary +
    speed65 +
    speed70 +
    mlda21 +
    bac8 +
    state_abb +
    region:year_factor +
    state_abb:year_trend,
  data = locfilter
)

modelsum <- summary(model)
coef(summary(model))[c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
  
), ]


library("sandwich")
se_statecluster = sqrt(diag(vcovCL(model,
                                   cluster = ~state,
                                   type = "HC1")));

variables = c(
  "tax10",
  "unemployment_centered",
  "tax_unemployment",
  "age",
  "secondary",
  "adj_primary",
  "adj_secondary_primary",
  "speed65",
  "speed70",
  "mlda21",
  "bac8"
)
results = data.frame(
  Estimate = coef(model)[variables],
  Clustered_SE = se_statecluster[variables],
  
  row.names = variables
)
results$t_val = results$Estimate/results$Clustered_SE
results$p_value = 2 * pt(-abs(results$t_val), df = 47)
results = results %>% mutate("95% lower" = Estimate - qt(0.975, df = 47)*Clustered_SE, "95% upper" = Estimate + qt(0.975, df = 47)*Clustered_SE)

print(results)
