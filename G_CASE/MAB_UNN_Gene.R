library(tikzDevice)

U<-rnorm(1000,0,1)
f<-function(x){
 0.01*(-1*x^2-x)+1
}
#Y<--1*f(1)+U
y_1<-0
#y_1<-0.5


#K<-2

1+mean(as.numeric(f(K)+U>y_1))-mean(as.numeric(f(0)+U>y_1))
mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1))
mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1))
mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(3)+U>y_1))
mean(as.numeric(f(3)+U>y_1))-mean(as.numeric(f(4)+U>y_1))
mean(as.numeric(f(4)+U>y_1))-mean(as.numeric(f(5)+U>y_1))


T<-10000
ITE<-100
Ni<-1


K<-30

R1<-matrix(0,ITE,T)
R2<-matrix(0,ITE,T)
R3<-matrix(0,ITE,T)

#mm<-c(0.01,0.005,0.001)
mm<-c(1,0.1,0.01)



ph<-numeric(K)

N<-numeric(K)

for(ite in 1:ITE){
for(m in 1:3){
  
  
  
  
  kapt<-mm[m]
  
  U<-rnorm(Ni,0,1)
  
  
  
  #  ph_0<-0.4
  #  ph_1<-0.6
  #  ph_2<-0.4
  
  
  for(k in 1:(K+1)){
  ph[k]<-mean(as.numeric(f(k-1)+U>y_1))
  }
  
  
  #ph_1<-mean(as.numeric(f(1)+U>y_1))
  #ph_2<-mean(as.numeric(f(2)+U>y_1))
  
  
  for(k in 1:(K+1)){
    N[k]<-Ni
  }
  
  #N_0<-N
  #N_1<-N
  #N_2<-N
  
  
  
  g<-numeric(K)
  kap<-numeric(K)
  
for(t in 1:T){
  
  
  g[1]<-1+ph[K+1]-ph[1]+sqrt(2*log(t)*(1/N[1]+1/N[K+1]))
  for(k in 2:(K+1)){
    g[k]<-ph[k-1]-ph[k]+sqrt(2*log(t)*(1/N[k-1]+1/N[k]))
  }
  
  
  #g_0<-1+ph_2-ph_0+sqrt(2*log(t)*(1/N_0+1/N_2))
  #g_1<-ph_0-ph_1+sqrt(2*log(t)*(1/N_0+1/N_1))
  #g_2<-ph_1-ph_2+sqrt(2*log(t)*(1/N_1+1/N_2))
  
  kd<-which.max(g)
  #k<-which.max(c(g_0,g_1,g_2))
  
  #kap0<-max(kap*((N_0+N_2)/log(t)),0)
  #kap1<-max(kap*((N_0+N_1)/log(t)),0)
  #kap2<-max(kap*((N_2+N_1)/log(t)),0)
  
  kap[1]<-max(kapt*((N[1]+N[K+1])/log(t)),0)
  for(k in 2:(K+1)){
    kap[k]<-max(kapt*((N[k]+N[k-1])/log(t)),0)
  }
  
  
  
  
  if((1==kd)&&(N[1]>=kap[1]*N[K+1])){
    N[K+1]<-N[K+1]+1
    ph[K+1]<-((N[K+1]-1)/N[K+1])*ph[K+1]+(1/N[K+1])*as.numeric(f(K)+rnorm(1,0,1)>y_1)
  }else if((1==kd)&&(N[1]<kap[1]*N[K+1])){
    N[1]<-N[1]+1
    ph[1]<-((N[1]-1)/N[1])*ph[1]+(1/N[1])*as.numeric(f(0)+rnorm(1,0,1)>y_1)
  }
  
  for(k in 2:(K+1)){
    if((k==kd)&&(N[k]>=kap[k]*N[k])){
      N[k-1]<-N[k-1]+1
      ph[k-1]<-((N[k-1]-1)/N[k-1])*ph[k-1]+(1/N[k-1])*as.numeric(f(k-2)+rnorm(1,0,1)>y_1)
    }else if((k==kd)&&(N[k]<kap[k]*N[k])){
      N[k]<-N[k]+1
      ph[k]<-((N[k]-1)/N[k])*ph[k]+(1/N[k])*as.numeric(f(k-1)+rnorm(1,0,1)>y_1)
    }
  }
  
  
  
  
  
  if(m==1){
    R1[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  if(m==2){
    R2[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  if(m==3){
    R3[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  
  
  
  
}
}
}


c(ph_0,ph_1,ph_2)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)



plot(apply(R1,2,mean),type="l")
plot(apply(R2,2,mean),type="l")
plot(apply(R3,2,mean),type="l")
     
plot(apply(R1,2,quantile,prob=0.75),type="l")
plot(apply(R2,2,quantile,prob=0.75),type="l")
plot(apply(R3,2,quantile,prob=0.75),type="l")





tikz('tikz2.tex',width = 3.5, height = 3)

plot(apply(R1,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=2, lty=1, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R2,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=3,lty=2, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R3,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="", col=4,lty=3, lwd=1, xaxt="n")
axis(side=1,at=c(0,200,400,600,800,1000),labels=c(0,2000,4000,6000,8000,10000))
legend(2, 5000, legend=c("kap=1","kap=0.1","kap=0.01"), col=c("red","green","blue"), lty=c(1,2,3), cex=0.8)

dev.off() 





plot(apply(R1,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=2, lty=1, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R2,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=3,lty=2, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R3,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="", col=4,lty=3, lwd=1, xaxt="n")
axis(side=1,at=c(0,200,400,600,800,1000),labels=c(0,2000,4000,6000,8000,10000))
legend(2, 5000, legend=c("kap=1","kap=0.1","kap=0.01"), col=c("red","green","blue"), lty=c(1,2,3), cex=0.8)
