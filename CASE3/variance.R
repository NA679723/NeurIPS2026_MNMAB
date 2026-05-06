X1<-rnorm(10000,0,1)
X2<-rnorm(10000,0,1)
X3<-rnorm(10000,0,1)
X4<-rnorm(10000,0,1)
Z1<-apply(cbind(X1,X2),1,min)
Z2<-apply(cbind(X3,X4),1,min)
var(Z1-Z2)




