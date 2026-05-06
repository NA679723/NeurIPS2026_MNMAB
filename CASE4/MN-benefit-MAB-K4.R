
library(tikzDevice)
library(tictoc)


U<-rnorm(1000,0,1)
f<-function(x){
  t<-x
  -t^2-t+1
}
#Y<--1*f(1)+U
y_1<-0
#y_1<-0.5
1+mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(0)+U>y_1))
mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1))
mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1))
mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(3)+U>y_1))


T<-10000
ITE<-100
N<-10


R1<-matrix(0,ITE,T)
R2<-matrix(0,ITE,T)
R3<-matrix(0,ITE,T)

N0v<-matrix(0,ITE,3)
N1v<-matrix(0,ITE,3)
N2v<-matrix(0,ITE,3)
N3v<-matrix(0,ITE,3)

#mm<-c(0.01,0.005,0.001)
mm<-c(1,0.1,0.01)


for(ite in 1:ITE){
for(m in 1:3){
  
  kap<-mm[m]
  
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
  
  g_0<-1+ph_3-ph_0+sqrt(2*log(t)*(1/N_0+1/N_2))
  g_1<-ph_0-ph_1+sqrt(2*log(t)*(1/N_0+1/N_1))
  g_2<-ph_1-ph_2+sqrt(2*log(t)*(1/N_1+1/N_2))
  g_3<-ph_2-ph_3+sqrt(2*log(t)*(1/N_2+1/N_3))
  
  k<-which.max(c(g_0,g_1,g_2,g_3))
  
  kap0<-max(kap*((N_0+N_3)/log(t)),0)
  kap1<-max(kap*((N_0+N_1)/log(t)),0)
  kap2<-max(kap*((N_2+N_1)/log(t)),0)
  kap3<-max(kap*((N_3+N_2)/log(t)),0)
  
  if((1==k)&&(N_0>=kap0*N_3)){
    N_3<-N_3+1
    ph_3<-((N_3-1)/N_3)*ph_3+(1/N_3)*as.numeric(f(3)+rnorm(1,0,1)>y_1)
  }
  else if((1==k)&&(N_0<kap0*N_3)){
    N_0<-N_0+1
    ph_0<-((N_0-1)/N_0)*ph_0+(1/N_0)*as.numeric(f(0)+rnorm(1,0,1)>y_1)
  }
  if((2==k)&&(N_1>=kap1*N_0)){
    N_0<-N_0+1
    ph_0<-((N_0-1)/N_0)*ph_0+(1/N_0)*as.numeric(f(0)+rnorm(1,0,1)>y_1)
  }
  else if((2==k)&&(N_1<kap1*N_0)){
    N_1<-N_1+1
    ph_1<-((N_1-1)/N_1)*ph_1+(1/N_1)*as.numeric(f(1)+rnorm(1,0,1)>y_1)
  }
 if((3==k)&&(N_2>=kap2*N_1)){
    N_1<-N_1+1
    ph_1<-((N_1-1)/N_1)*ph_1+(1/N_1)*as.numeric(f(1)+rnorm(1,0,1)>y_1)
  }
  else if((3==k)&&(N_2<kap2*N_1)){
    N_2<-N_2+1
    ph_2<-((N_2-1)/N_2)*ph_2+(1/N_2)*as.numeric(f(2)+rnorm(1,0,1)>y_1)
  }
  
  if((4==k)&&(N_3>=kap2*N_2)){
    N_2<-N_2+1
    ph_2<-((N_2-1)/N_2)*ph_2+(1/N_2)*as.numeric(f(2)+rnorm(1,0,1)>y_1)
  }
  else if((4==k)&&(N_3<kap2*N_1)){
    N_3<-N_3+1
    ph_3<-((N_3-1)/N_3)*ph_3+(1/N_3)*as.numeric(f(3)+rnorm(1,0,1)>y_1)
  }
  
#  kap<-1.000001*kap
  
  if(m==1){
    R1[ite,t]<-(N_0+N_2+N_3-2*N)
  }
  if(m==2){
    R2[ite,t]<-(N_0+N_2+N_3-2*N)
  }
  if(m==3){
    R3[ite,t]<-(N_0+N_2+N_3-2*N)
  }
  
}
  
  N0v[ite,m]<-N_0
  N1v[ite,m]<-N_1
  N2v[ite,m]<-N_2
  N3v[ite,m]<-N_3
  
}

}



tikz('tikz2_4.tex',width = 3.5, height = 3)

plot(apply(R1,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=2, lty=1, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R2,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="",col=3,lty=2, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(apply(R3,2,mean)[10*(1:1000)],type="l",ylim=c(0,5000),xlab="",ylab="", col=4,lty=3, lwd=1, xaxt="n")
axis(side=1,at=c(0,200,400,600,800,1000),labels=c(0,2000,4000,6000,8000,10000))
legend(2, 5000, legend=c("kap=1","kap=0.1","kap=0.01"), col=c("red","green","blue"), lty=c(1,2,3), cex=0.8)

dev.off() 




C1<-numeric(ITE)
for(ite in 1:ITE){
  C1[ite]<-as.numeric(which.max(c(N0v[ite,1],N1v[ite,1],N2v[ite,1],N3v[ite,1]))==2)
}
mean(C1)
C2<-numeric(ITE)
for(ite in 1:ITE){
  C2[ite]<-as.numeric(which.max(c(N0v[ite,2],N1v[ite,2],N2v[ite,2],N3v[ite,1]))==2)
}
mean(C2)
C3<-numeric(ITE)
for(ite in 1:ITE){
  C3[ite]<-as.numeric(which.max(c(N0v[ite,3],N1v[ite,3],N2v[ite,3],N3v[ite,1]))==2)
}
mean(C3)





c(ph_0,ph_1,ph_2)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)



plot(apply(R1,2,mean),type="l")
plot(apply(R2,2,mean),type="l")
plot(apply(R3,2,mean),type="l")
     
plot(apply(R1,2,quantile,prob=0.75),type="l")
plot(apply(R2,2,quantile,prob=0.75),type="l")
plot(apply(R3,2,quantile,prob=0.75),type="l")
