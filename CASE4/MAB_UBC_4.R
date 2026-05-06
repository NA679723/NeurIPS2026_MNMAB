
library(tikzDevice)
library(tictoc)

U<-rnorm(1000000,0,1)
f<-function(x){
  -1*x^2-x+1
}
#Y<--1*f(1)+U
#y_1<-0
mean(as.numeric(f(0)+U<y_1))
mean(as.numeric(f(1)+U<y_1))
mean(as.numeric(f(2)+U<y_1))
mean(as.numeric(f(3)+U<y_1))

T<-10000
ITE<-100

R<-matrix(0,ITE,T)


Ra<-matrix(0,ITE,T)

N0v<-matrix(0,ITE,1)
N1v<-matrix(0,ITE,1)
N2v<-matrix(0,ITE,1)
N3v<-matrix(0,ITE,1)

for(ite in 1:ITE){
  
  U<-rnorm(N,0,1)
  
  
#  ph_0<-0.4
#  ph_1<-0.6
#  ph_2<-0.4
  
  
  
  ph_0<-mean(as.numeric(f(0)+U>y_1))
  ph_1<-mean(as.numeric(f(1)+U>y_1))
  ph_2<-mean(as.numeric(f(2)+U>y_1))
  ph_3<-mean(as.numeric(f(3)+U>y_1))
  
  N_0<-N
  N_1<-N
  N_2<-N
  N_3<-N
  
  
  
  
for(t in 1:T){
  
  g_0<-ph_0+sqrt(2*log(t)*(1/N_0))
  g_1<-ph_1+sqrt(2*log(t)*(1/N_1))
  g_2<-ph_2+sqrt(2*log(t)*(1/N_2))
  g_3<-ph_3+sqrt(2*log(t)*(1/N_3))
  
  k<-which.max(c(g_0,g_1,g_2,g_3))

  if((1==k)){
    N_0<-N_0+1
    ph_0<-((N_0-1)/N_0)*ph_0+(1/N_0)*as.numeric(f(0)+rnorm(1,0,1)<y_1)
  }
  if((2==k)){
    N_1<-N_1+1
    ph_1<-((N_1-1)/N_1)*ph_1+(1/N_1)*as.numeric(f(1)+rnorm(1,0,1)<y_1)
  }
  if((3==k)){
    N_2<-N_2+1
    ph_2<-((N_2-1)/N_2)*ph_2+(1/N_2)*as.numeric(f(2)+rnorm(1,0,1)<y_1)
  }
  if((4==k)){
    N_3<-N_3+1
    ph_3<-((N_3-1)/N_3)*ph_3+(1/N_3)*as.numeric(f(3)+rnorm(1,0,1)<y_1)
  }
  
  #  kap<-1.000001*kap
  
  R[ite,t]<-(N_0+N_2+N_3-2*N)
  
  Ra[ite,t]<-(N_0+N_1-2*N)
  N0v[ite]<-N_0
  N1v[ite]<-N_1
  N2v[ite]<-N_2
  N3v[ite]<-N_3
  
}
}


c(ph_0,ph_1,ph_2)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)



C1<-numeric(ITE)
for(ite in 1:ITE){
  C1[ite]<-as.numeric(which.max(c(N0v[ite],N1v[ite],N2v[ite],N3v[ite]))==3)
}
mean(C1)



tikz('tikz24.tex',width = 3.5, height = 3)


plot(apply(R,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(Ra,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(apply(RTH,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=4,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R1,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R2,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R3,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=4)


dev.off() 




plot(apply(R,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(Ra,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(apply(RTH,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=4,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R1,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R2,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(apply(R3,2,mean),type="l",ylim=c(0,5000),xlab="",ylab="",col=4)




#plot(apply(R,2,quantile,prob=0.975),type="l",ylim=c(0,500),xlab="",lty=5,ylab="")
#par(new=T)
#plot(apply(R1,2,quantile,prob=0.975),type="l",ylim=c(0,500),xlab="",ylab="",col=1)
#par(new=T)
#plot(apply(R2,2,quantile,prob=0.975),type="l",ylim=c(0,500),xlab="",ylab="",col=2)
#par(new=T)
#plot(apply(R3,2,quantile,prob=0.975),type="l",ylim=c(0,500),xlab="",ylab="",col=3)


#plot(apply(R,2,quantile,prob=0.075),type="l",ylim=c(0,500),xlab="",lty=5,ylab="")
#par(new=T)
#plot(apply(R1,2,quantile,prob=0.075),type="l",ylim=c(0,500),xlab="",ylab="",col=1)
#par(new=T)
#plot(apply(R2,2,quantile,prob=0.075),type="l",ylim=c(0,500),xlab="",ylab="",col=2)
#par(new=T)
#plot(apply(R3,2,quantile,prob=0.075),type="l",ylim=c(0,500),xlab="",ylab="",col=3)
