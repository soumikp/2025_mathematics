require(tidyverse)
require(data.table)

gdp <- read_tsv("rawdata_2004.txt")
gdp <- gdp %>% 
  mutate(Year = as.integer(Year)) %>%
  select(-ID) %>%
  filter(Year == 2017) %>%
  arrange(Country)
countries <- read_tsv("western_countries.txt")
countries <- countries %>% 
  mutate(Country = toupper(Country))
gdp <- gdp %>% filter(Country %in% countries$Country)



homicide <- read_csv("homicide-rates-from-firearms.csv")
homicide <- homicide %>% 
  filter(Year == 2017) %>% 
  mutate(Entity = toupper(Entity)) %>% 
  rename(Country  = Entity) %>% 
  rename(Deaths = `Deaths - Physical violence by firearm - Sex: Both - Age: Age-standardized (Rate) (deaths per 100,000)`)
  
data <- inner_join(gdp, homicide)%>% filter(GDP < 8e+04)


ggplot(data %>% filter(GDP < 8e+04), 
       aes(x = GDP, 
           y = Deaths)) +
  geom_point() 

summary(lm(Deaths~GDP, data = data %>% filter(Country != "UNITED STATES")))


ewd.finder(cbind(data$Deaths, data$GDP), 5)


lm(Deaths~GDP, data = data)












new.data <- read_tsv("data2.txt", col_names = FALSE)

new.data <- new.data %>% 
  filter(is.na(X4)==TRUE, 
         is.na(X6)==TRUE) %>% 
  select(Country = X1, 
         LE = X3, 
         HS = X5) %>%
  mutate(Country = toupper(Country), 
         LE = LE,
         HS = HS)

new.data <- cbind(new.data[,2], rep(1, nrow(new.data)), new.data[,3])
ewd.op <- rbind(lm(new.data[,1]~new.data[,3])$coefficients, 
                ewd.finder(new.data, 1/512)[-3],
                ewd.finder(new.data, 1/2)[-3]
                )

mod <- lm(new.data[,1] ~ new.data[,3])


boxcox(mod, 
       optimize = TRUE,
       lambda = c(-5, 5),
       objective.name = "Shapiro-Wilk")


ggplot(new.data, 
       aes(x = HS, 
           y = LE))  +
  geom_point() 

