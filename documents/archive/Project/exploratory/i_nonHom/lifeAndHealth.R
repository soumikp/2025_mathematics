require(tidyverse)
require(ggplot2)

data.le <- read_csv("life-expectancy.csv")
data.he <- read_csv("health-expenditure-and-financing-per-capita.csv")

data.le <- data.le %>% filter(Year == 2015)
data.he <- data.he %>% filter(Year == 2015)

data <- inner_join(data.le, data.he)

data <- data %>% select(-Code, -Year) %>% rename(Country = Entity, 
                                                 LE = 'Life expectancy (years)', 
                                                 HE = '(2010 int-$)')


data <- data %>% filter(HE > 2353.321)

data <- data %>% filter(LE > 77.5)

data <- data %>% mutate(HE = as.numeric(HE)/1000)

ggplot(data, aes(x = HE, y = LE, label = Country)) + 
  geom_point() + 
  geom_text(nudge_y = 0.2) + 
  geom_abline(aes(intercept = ewd.op[1,1], slope = ewd.op[1,2], color = "MLE")) + 
  geom_abline(aes(intercept = ewd.op[2,1], slope = ewd.op[2,2], color = "1/16")) + 
  geom_abline(aes(intercept = ewd.op[3,1], slope = ewd.op[3,2], color = "1/2")) +
  geom_abline(aes(intercept = ewd.op[4,1], slope = ewd.op[4,2], color = "MLE+D")) +
  scale_color_manual(labels = c("1/16", "1/2", "MLE","MLE + D"), 
                     values = cbbPalette[2:5]) + 
  theme_bw() +
  theme(legend.position = "bottom") +
  labs(color = expression(beta)) + 
  guides(color = guide_legend(nrow =1))
  
ewd.op <- rbind(lm(LE ~  HE, data = data)$coefficients,
                ewd.finder(cbind(data$LE, rep(1, nrow(data)), data$HE), 1/16)[1:2],
                ewd.finder(cbind(data$LE, rep(1, nrow(data)), data$HE), 1/2)[1:2],
                lm(LE ~  HE, data = data[data$HE<8,])$coefficients)
ewd.op



ewd.finder(cbind(data$LE, rep(1, nrow(data)), data$HE), 1/64)
