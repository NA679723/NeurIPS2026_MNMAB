U<-rnorm(1000,0,1)
f<-function(x){
 -1*x^2-x+1
}
#Y<--1*f(1)+U
y_1<-0
#y_1<-0.5
1+mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(0)+U>y_1))
mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1))
mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1))


T<-10000
ITE<-100
N<-1


R1<-matrix(0,ITE,T)
R2<-matrix(0,ITE,T)
R3<-matrix(0,ITE,T)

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
  
  N_0<-N
  N_1<-N
  N_2<-N
  
  
  
  
for(t in 1:T){
  
  g_0<-1+ph_2-ph_0+sqrt(2*log(t)*(1/N_0+1/N_2))
  g_1<-ph_0-ph_1+sqrt(2*log(t)*(1/N_0+1/N_1))
  g_2<-ph_1-ph_2+sqrt(2*log(t)*(1/N_1+1/N_2))
  
  k<-which.max(c(g_0,g_1,g_2))
  
  kap0<-max(kap*((N_0+N_2)/log(t)),0)
  kap1<-max(kap*((N_0+N_1)/log(t)),0)
  kap2<-max(kap*((N_2+N_1)/log(t)),0)
  
  if((1==k)&&(N_0>=kap0*N_2)){
    N_2<-N_2+1
    ph_2<-((N_2-1)/N_2)*ph_2+(1/N_2)*as.numeric(f(2)+rnorm(1,0,1)>y_1)
  }
  else if((1==k)&&(N_0<kap0*N_2)){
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
    ph_1<-((N_1-1)/N_1)*ph_1+(1/N_1)*as.numeric(f(1)+rnorm(1,0,10)>y_1)
  }
  else if((3==k)&&(N_2<kap2*N_1)){
    N_2<-N_2+1
    ph_2<-((N_2-1)/N_2)*ph_2+(1/N_2)*as.numeric(f(2)+rnorm(1,0,1)>y_1)
  }
  
#  kap<-1.000001*kap
  
  if(m==1){
    R1[ite,t]<-(N_0+N_2-2*N)
  }
  if(m==2){
    R2[ite,t]<-(N_0+N_2-2*N)
  }
  if(m==3){
    R3[ite,t]<-(N_0+N_2-2*N)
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
