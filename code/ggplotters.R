require(tidyverse)

inf.func<-function(x, theta = 0, tune){
  j.func<-function(x, k){(x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)}
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  return((x-theta)*(1-exp(-dnorm(x-theta)/tune))*(1/j))
}


w.dpd <- function(x, tune){
  x^tune
}

# inf.func <- function(x, tune){
#   ifelse(tune == 0, 1, pexp(x, rate = 1/tune))
# }


cbbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

x <- seq(-4, 4, 0.001)

d <- data.frame(beta = as.factor(rep(c(0, 1/16, 1/8, 4), each = length(x))), 
           y = c(x, 
                 sapply(x, inf.func, tune = 1/16),
                 sapply(x, inf.func, tune = 1/8),
                 sapply(x, inf.func, tune = 4)),
           x = rep(x, times = 4))

d <- as_tibble(d) %>% mutate(beta = as.factor(beta))


ggplot(d, aes(x = x, y= y, 
              group = beta, 
              linetype = beta, 
              color = beta, 
              shape = beta)) + 
  geom_line(size = 1) + 
  labs(color = expression(beta), linetype = expression(beta)) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab(expression(paste("IF(t)"))) + 
  xlab("t")+
  guides(group = guide_legend(nrow =1),
         linetype = guide_legend(nrow =1),
         color = guide_legend(nrow =1)) + 
  geom_hline(yintercept = 0, linetype = 3, size = 0.5) + 
  geom_vline(xintercept = 0, linetype = 3, size = 0.5) + 
  scale_colour_manual(values=cbbPalette[c(1,2,3,4)], 
                        labels = c("0 (in limit)","1/16", "1/8", "4")) +
  scale_linetype_manual(values=c(1, 2, 3, 6), 
                        labels = c("0 (in limit)","1/16", "1/8", "4")) 
  # labs(title = expression(paste("Weight functions of some members of DPD(", 
  #                               alpha, ") family", sep = "")), 
  #      subtitle = expression(paste(alpha,"">="0", sep = ""))) +
  # scale_color_manual(values=cbbPalette[1:6], 
  #                    labels = c("0","0.2", "0.4", "0.6", "0.8", "1"))




# ggplot(data.frame(x=c(0, 3)), aes(x = x)) + 
#   stat_function(fun = weight.dpd, args = list(par = 0), color = cbbPalette[2]) + 
#   stat_function(fun = weight.dpd, args = list(par = 0.2), color = cbbPalette[3]) + 
#   stat_function(fun = weight.dpd, args = list(par = 0.4), color = cbbPalette[4]) + 
#   stat_function(fun = weight.dpd, args = list(par = 0.6), color = cbbPalette[5]) + 
#   stat_function(fun = weight.dpd, args = list(par = 0.8), color = cbbPalette[6]) +
#   stat_function(fun = weight.dpd, args = list(par = 1), color = cbbPalette[7]) + 
#   theme_bw() + 
#   xlab(label = "t") + 
#   ylab(label = "w(t)") + 
#   labs(title = expression(paste("Weight functions of some members of DPD(", 
#                                 alpha, ") family", sep = "")), 
#        subtitle = expression(paste(alpha,"">="0", sep = ""))) + 
#   guide_legend(title = "expression(alpha)")
#   
