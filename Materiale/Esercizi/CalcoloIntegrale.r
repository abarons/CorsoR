

# Calcolo Integrale ----------------------------------------------

y<-function(x){
  return(x^2*log(x+1)/(x+1))
}

midPointRule<-function(a,b,M){

h<-(b-a)/M
I<-seq(from=a,to=b,by=h)
area<-0

for(i in 1:(length(I)-1)){
  area<-area+h*y((I[i]+I[i+1])/2)
}

return(area)

}


# Test --------------------------------------------------------------------

midPointRule(5,20,1000)

# Approccio piu' matematico... --------------------------------------------

integrate(y,lower=5,upper=20)


  
  