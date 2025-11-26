f<-function(x){
  1-exp(-x) 
}

g<-function(x){
  return(x^(0.5))
}

h1<-function(x){
  (x^(0.25))*tanh(x)
}

h2<-function(x){
  tanh(x)
}

# h3<-function(x){
#   interim<-(tanh(x)/x)
#   integrate(integrate(interim, 0, x)$value
# }
# integrate(integrate())


plot(f, 0, 10)
plot(h2, 0, 10, add=TRUE)

0, col="RED", ylim=c(0, 1.5))
plot(h1, 0, 1000), add=TRUE)


, add=TRUE, col="GREEN")
#plot(g, 0, 1000, add=TRUE, col="BLUE")
