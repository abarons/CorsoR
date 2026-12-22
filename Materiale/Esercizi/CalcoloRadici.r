

# Calcolo Radici ------------------------------------------------

y<-function(x){
  return(x^2-2.71*x+1.18)
}

x<-seq(-10,10,0.01)
plot(x,y(x))
abline(0,0,col="red")

#Zoom tra 0 e 0
x<-seq(-0,5,0.001)
plot(x,y(x))
abline(0,0,col="red")

#Zoom tra 0.5 e 2.5
x<-seq(0.5,2.5,0.001)
plot(x,y(x))
abline(0,0,col="red")


a<--1
#a<-3
optim<-c()
optim[1]<-0
res<-1
toll<-1e-6
iter<-1
while(res>toll){
  optim[iter+1]<-a-y(a)*(optim[iter]-a)/(y(optim[iter])-y(a))
  iter<-iter+1
  res<-abs(optim[iter]-optim[iter-1])
}
optim
