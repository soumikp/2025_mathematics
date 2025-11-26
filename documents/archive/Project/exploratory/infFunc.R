inf.func<-function(x, theta, tune){
  j.func<-function(x, k){(x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)}
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  return((x-theta)*(1-exp(-dnorm(x-theta)/tune))*(1/j))
}

x<-seq(-4, 4, 0.01)



ggplot(data.frame(x = x), aes(x = x)) + 
  stat_function(fun =  function(x){x},color = cbbPalette[1], size = 0.5) + 
  stat_function(fun = inf.func, args = list(theta = 0, tune = 1/16), color = cbbPalette[2], size = 1.1) + 
  stat_function(fun = inf.func, args = list(theta = 0, tune = 1/8), color = cbbPalette[3], size = 1.1) + 
  stat_function(fun = inf.func, args = list(theta = 0, tune = 4), color = cbbPalette[4],  size = 1.1) + 
  geom_hline(yintercept = 0, linetype = 5, size = 0.25) + 
  geom_vline(xintercept = 0, linetype = 5, size = 0.25) + 
  labs(linetype = expression(beta), 
       color = expression(beta)) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab("IF(x)") + 
  xlab("x")+
  guides(color = guide_legend(nrow =1)) + 
  # labs(title = expression(paste("Weight functions of some members of DPD(", 
  #                               alpha, ") family", sep = "")), 
  #      subtitle = expression(paste(alpha,"">="0", sep = ""))) +
  scale_color_manual(values=cbbPalette[2:7], 
                     labels = c("1/1024", 
                                "1/64", 
                                "1/4", 
                                "1", 
                                "4")) + 
  scale_linetype_manual(values = 1:6,
                        labels = c("1/1024", 
                                   "1/64", 
                                   "1/4", 
                                   "1", 
                                   "4"))

y0<-x
y1<-sapply(x, inf.func, theta=0, tune=0.0625)

y3<-sapply(x, inf.func, theta=0, tune=0.125)

y6<-sapply(x, inf.func, theta=0, tune=4)

pp<-wesanderson::wes_palette("Darjeeling1")

plot(x, y0, type="l", col=pp[5], lty=1, lwd=3, 
     xlab="x", ylab="IF(x)", main="IF for MEWDE at N(0, 1) model.")
points(x, y1, type="l", col=pp[2], lty=2, lwd=3)
points(x, y3, type="l", col=pp[1], lty=3, lwd=3)
points(x, y6, type="l", col=pp[3], lty=4, lwd=3)
abline(h=0, v=0, lty=5)

legend(x="topleft", 
       legend=c("MLE", "MEWDE(1/16)", "MEWDE(1/8)", "MEWDE(4)"), 
      lty=c(1,2,3,4),
       lwd=3, 
       col=c(pp[5], pp[2], pp[1], pp[3]),
      y.intersp=0.3,
      bty="n")

plotly::plot_ly(x=~x)%>%
  add_trace(y=~y0, 
            type="scatter", 
            mode="lines",
            name="MLE")%>%
  add_trace(y=~y1, 
            type="scatter", 
            mode="lines",
            name="MEWDE(0.125)")%>%
  add_trace(y=~y3, 
            type="scatter", 
            mode="lines",
            name="MEWDE(0.5)")%>%
  add_trace(y=~y6, 
            type="scatter", 
            mode="lines",
            name="MEWDE(4)")%>%
  layout(yaxis = list(linecolor = "black", 
                      linewidth = 0.5,
                      mirror = T, 
                      title="IF(y)"),
         xaxis = list(linecolor = "black", 
                      linewidth = 0.5, 
                      mirror = T, 
                      title="y"), 
         title="Fig. 2: Influence Function of minimum EWD estimators.")

