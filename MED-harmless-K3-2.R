
library(tikzDevice)
library(tictoc)

#theta<-0.1305
#theta<-0.341075
#theta<-0.1
theta<-0.3
#theta<-0.05


N0v<-numeric(ITE)
N1v<-numeric(ITE)
N2v<-numeric(ITE)

U<-rnorm(1000000,0,1)
f<-function(x){
  -1*x^2-x+1
}
#Y<--1*f(1)+U
#y_1<-0
mean(as.numeric(f(0)+U>y_2))-mean(as.numeric(f(0)+U>y_1))
mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1))
mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1))


N<-10

T<-10000
ITE<-100

RTH<-matrix(0,ITE,T)


for(ite in 1:ITE){
  
  U<-rnorm(N,0,1)
  
  
  #  ph_0<-0.4
  #  ph_1<-0.6
  #  ph_2<-0.4
  
  
  alpha_0<-mean(as.numeric(f(0)+U>y_2))-mean(as.numeric(f(0)+U>y_1))
  beta_0<-1-(mean(as.numeric(f(0)+U>y_2))-mean(as.numeric(f(0)+U>y_1)))
  
  alpha_1<-mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1))
  beta_1<-1-(mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))
  
  alpha_2<-mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1))
  beta_2<-1-(mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))
  
  #ph_0<-mean(as.numeric(f(0)+U>y_1))
  #ph_1<-mean(as.numeric(f(1)+U>y_1))
  #ph_2<-mean(as.numeric(f(2)+U>y_1))
  
  N_0<-N
  N_1<-N
  N_2<-N
  
  
  
  
  for(t in 1:T){
    
    
    g_0<-rbeta(1,alpha_0,beta_0)
    g_1<-rbeta(1,alpha_1,beta_1)
    g_2<-rbeta(1,alpha_2,beta_2)
    
    
    k<-min(subset((as.numeric(c(g_0>theta,g_1>theta,g_2>theta)))*c(1,2,3),(as.numeric(c(g_0>theta,g_1>theta,g_2>theta)))*c(1,2,3)!=0))
    if(k==0){
      k<-sample(c(1,2,3),1,prob=c(1/3,1/3,1/3))
    }
    
    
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
    
    #  kap<-1.000001*kap
    
    RTH[ite,t]<-(N_0+N_2-2*N)
    
  }
  N0v[ite]<-N_0
  N1v[ite]<-N_1
  N2v[ite]<-N_2
}


### Table information
apply(RTH,2,mean)[2000]
apply(RTH,2,mean)[4000]
apply(RTH,2,mean)[6000]
apply(RTH,2,mean)[8000]
apply(RTH,2,mean)[10000]

mean(N0v)
mean(N1v)
mean(N2v)



C1<-numeric(ITE)
for(ite in 1:ITE){
  C1[ite]<-as.numeric(which.max(c(N0v[ite],N1v[ite],N2v[ite]))==2)
}
mean(C1)



