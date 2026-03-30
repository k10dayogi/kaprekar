#main function
kaprekar.steps<-function(x){
  #convert numeric argument into digits
  y<-strsplit(as.character(x),"")[[1]]
  a<-as.numeric(y[1]);b<-as.numeric(y[2]);c<-as.numeric(y[3]);d<-as.numeric(y[4])
  # error check
  if(length(y)!=4){stop("Number must be four digits.")}
  if(a==b & b==c & c==d){stop("Digits must not all be the same.")}
  #program start
  n<-0;v<-vector("numeric",4);v[1]<-a;v[2]<-b;v[3]<-c;v[4]<-d
  print(v)
  #while the number is not kaprekar's constant
  while(!all(v==c(6,1,7,4))){
    #reorder vectors in descending and asceding order.
    v0<-v[order(v,decreasing=TRUE)];v1<-rev(v0)
    #change vector to numbers and difference.
    upper.number<-as.numeric(paste0(v0[1],v0[2],v0[3],v0[4]))
    lower.number<-as.numeric(paste0(v1[1],v1[2],v1[3],v1[4]))
    difference <- upper.number-lower.number
    #revert difference back to vector. increment step counter.
    v<-as.numeric(strsplit(as.character(difference),"")[[1]])
    if(length(v)<4){v[4]<-v[3];v[3]<-v[2];v[2]<-v[1];v[1]<-0}
    print(v);n<-n+1
  }
  max.n<<-n
  print(paste("Process took",n,"steps."))
}
#test for all 4-digit numbers?
w<-vector("numeric",9000)
for(i in 1:9){
  for(j in 0:9){
    for(k in 0:9){
      for(m in 0:9){
        if(i==j & j==k & k==m){next}
        kaprekar.steps(as.numeric(paste0(i,j,k,m)))
        max.n->w[1000*(i-1)+100*j+10*k+m+1]
      }
    }
  }
}
print(w)

#Distribution of complexity
z<-vector("numeric",7)
for(i in 1:7){length(which(w==i))/9000->z[i]}
pie(z)
title(main="Distribution of Kaprekar Step Count")