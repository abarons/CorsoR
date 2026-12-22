#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
int factorize(double elem){
  
    if(elem>=0 && elem<0.25){
      return(1);
    }
    
    if(elem>=0.25 && elem<0.5){
      return(2);
    }
    
    if(elem>=0.5 && elem<0.75){
      return(3);
    }
    
    if(elem>=0.75){
      return(4);
    }
}

// [[Rcpp::export]]     
NumericMatrix letItSlow(NumericMatrix x){
 int row = x.nrow();
 int col = x.ncol();
   for(int i = 0; i<row ; i++){
     for(int j = 0; j<col ; j++){
       x(i,j)=factorize(x(i,j));
     } 
   }
   return(x);
}