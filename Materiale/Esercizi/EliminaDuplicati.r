

# Elimina Duplicati -------------------------------------------------------

eliminaDuplicati<-function(string){
  a_char<-tolower(unlist(strsplit(string,"")))
  a_index<-c()
 for(i in 1:length(a_char)){
   if(a_char[i]==" "){
     next()
   }
  cont<-0
   for(j in 1:length(a_char)){
     if(a_char[i]==a_char[j]){
      cont<-cont+1
       if(cont>1){
         a_index<-append(a_index,j)
       }
    }
  }
 }
  if(length(a_index)==0){
    return(string)
  }
  a_char<-a_char[-a_index]
  output<-paste(a_char,collapse = " ")
  return(output)
 }

