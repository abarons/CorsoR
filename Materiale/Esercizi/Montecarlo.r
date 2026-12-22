
# Montecarlo ------------------------------------------------

#Punti del primo semipiano della circonferenza di raggio 1
y<-function(x){
  return(sqrt(1-x^2))
}

#Equazione di una circonferenza di raggio 1
y2<-function(x,y){
  return(x^2+y^2)
}


montecarloPI<-function(n){

#Eseguo lanci casuali tra 0 e 1
xsim<-runif(n,0,1)
ysim<-runif(n,0,1)
mat_sim<-cbind(xsim,ysim)

#Plotto il semicerchio del primo piano e i punti simulati
x<-seq(0,1,0.0001)
fun<-y(x)
mat_area<-cbind(x=x,y=fun)
colnames(mat_area)<-c("x","y")
plot(x,fun,pch=19)
points(mat_sim,col="red")

#Calcolo se il punto della simulazione è contenuto nel semicerchio
a_range<-c()
for(i in 1:nrow(mat_sim)){
  if(y2(mat_sim[i,1],mat_sim[i,2])<=1){
    a_range[i]<-1
  }else{
    a_range[i]<-0
  }
}

mat_sim<-cbind(mat_sim,a_range)
colnames(mat_sim)<-c("xsim","ysim","FlagCheck")

#L'area è uguale a Nr.PuntiNelSemicerchio/Nr.PuntiTotali
#Poichè è una circonferenza di raggio 1, allora Area = Pigreco/4 = Nr.PuntiNelSemicerchio/Nr.PuntiTotali
#Calcolo quindi pigreco per formula inversa
pigreco<-4*sum(mat_sim[,3])/nrow(mat_sim)

return(pigreco)

}


# Test --------------------------------------------------------------------

montecarloPI(100)
montecarloPI(1000)
montecarloPI(10000)
montecarloPI(100000)
