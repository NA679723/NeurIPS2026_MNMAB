
library(tikzDevice)
library(tictoc)

theta<-0.1305

U<-rnorm(1000000,0,1)
f<-function(x){
  -1*x^2-x+1
}
#Y<--1*f(1)+U
#y_1<-0
mean(as.numeric(f(0)+U<y_1))
mean(as.numeric(f(1)+U<y_1))
mean(as.numeric(f(2)+U<y_1))

T<-10000
ITE<-100

RTH<-matrix(0,ITE,T)


for(ite in 1:ITE){
  
  U<-rnorm(N,0,1)
  
  
  #  ph_0<-0.4
  #  ph_1<-0.6
  #  ph_2<-0.4
  
  
  alpha_0<-1#mean(as.numeric(f(0)+U>y_1))
  beta_0<-1#N-mean(as.numeric(f(0)+U>y_1))
  
  alpha_1<-1#mean(as.numeric(f(1)+U>y_1))
  beta_1<-1#N-mean(as.numeric(f(1)+U>y_1))
  
  alpha_2<-1#mean(as.numeric(f(2)+U>y_1))
  beta_2<-1#N-mean(as.numeric(f(2)+U>y_1))
  
  
  alpha_3<-1#mean(as.numeric(f(2)+U>y_1))
  beta_3<-1#N-mean(as.numeric(f(2)+U>y_1))
  
  #ph_0<-mean(as.numeric(f(0)+U>y_1))
  #ph_1<-mean(as.numeric(f(1)+U>y_1))
  #ph_2<-mean(as.numeric(f(2)+U>y_1))
  
  N_0<-N
  N_1<-N
  N_2<-N
  N_3<-N
  
  
  
  
  for(t in 1:T){
    
    
    g_0<-rbeta(1,alpha_0,beta_0)
    g_1<-rbeta(1,alpha_1,beta_1)
    g_2<-rbeta(1,alpha_2,beta_2)
    g_3<-rbeta(1,alpha_3,beta_3)
    
    k<-which.min((1-as.numeric(c(g_0>theta,g_1>theta,g_2>theta,g_3>theta)))*c(abs(g_0-theta),abs(g_1-theta),abs(g_2-theta),abs(g_3-theta)))
    
    if((1==k)){
      N_0<-N_0+1
      alpha_0<-alpha_0+as.numeric(f(0)+rnorm(1,0,1)<y_1)*as.numeric(f(0)+rnorm(1,0,1)>y_2)
      beta_0<-beta_0+(1-as.numeric(f(0)+rnorm(1,0,1)<y_1))*as.numeric(f(0)+rnorm(1,0,1)>y_2)
    }
    if((2==k)){
      N_1<-N_1+1
      alpha_1<-alpha_1+as.numeric(f(1)+rnorm(1,0,1)<y_1)*as.numeric(f(1)+rnorm(1,0,1)>y_2)
      beta_1<-beta_1+(1-as.numeric(f(1)+rnorm(1,0,1)<y_1))*as.numeric(f(1)+rnorm(1,0,1)>y_2)
    }
    if((3==k)){
      N_2<-N_2+1
      alpha_2<-alpha_2+as.numeric(f(2)+rnorm(1,0,1)<y_1)*as.numeric(f(2)+rnorm(1,0,1)>y_2)
      beta_2<-beta_2+(1-as.numeric(f(2)+rnorm(1,0,1)<y_1))*as.numeric(f(2)+rnorm(1,0,1)>y_2)
    }
    
    if((4==k)){
      N_3<-N_3+1
      alpha_3<-alpha_3+as.numeric(f(3)+rnorm(1,0,1)<y_1)*as.numeric(f(3)+rnorm(1,0,1)>y_2)
      beta_3<-beta_3+(1-as.numeric(f(3)+rnorm(1,0,1)<y_1))*as.numeric(f(3)+rnorm(1,0,1)>y_2)
    }
    
    #  kap<-1.000001*kap
    
    RTH[ite,t]<-(N_0+N_2+N_3-2*N)
    
  }
}


