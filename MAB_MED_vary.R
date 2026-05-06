
library(tikzDevice)
library(tictoc)


U<-rnorm(1000000,0,1)
f<-function(x){
  -1*x^2-x+1
}
#Y<--1*f(1)+U
y_1<-0
mean(as.numeric(f(0)+U<y_1))
mean(as.numeric(f(1)+U<y_1))
mean(as.numeric(f(2)+U<y_1))

T<-10000
ITE<-100


RTH1<-matrix(0,ITE,T)
RTH2<-matrix(0,ITE,T)
RTH3<-matrix(0,ITE,T)



theta<-0.1
#theta<-0.841579
#theta<-1


for(ite in 1:ITE){
  
  
  U<-rnorm(N,0,1)
  
  
  #  ph_0<-0.4
  #  ph_1<-0.6
  #  ph_2<-0.4
  
  
  alpha_0<-5#mean(as.numeric(f(0)+U>y_1))
  beta_0<-5#N-mean(as.numeric(f(0)+U>y_1))
  
  alpha_1<-5#mean(as.numeric(f(1)+U>y_1))
  beta_1<-5#N-mean(as.numeric(f(1)+U>y_1))
  
  alpha_2<-5#mean(as.numeric(f(2)+U>y_1))
  beta_2<-5#N-mean(as.numeric(f(2)+U>y_1))
  
  
  alpha_0<-mean(as.numeric(f(0)+U>y_1))
  beta_0<-N-mean(as.numeric(f(0)+U>y_1))
  
  alpha_1<-mean(as.numeric(f(1)+U>y_1))
  beta_1<-N-mean(as.numeric(f(1)+U>y_1))
  
  alpha_2<-mean(as.numeric(f(2)+U>y_1))
  beta_2<-N-mean(as.numeric(f(2)+U>y_1))
  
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
    
    k<-which.min((1-as.numeric(c(g_0>theta,g_1>theta,g_2>theta)))*c(abs(g_0-theta),abs(g_1-theta),abs(g_2-theta)))
    
    if((1==k)){
      N_0<-N_0+1
      alpha_0<-alpha_0+as.numeric(f(0)+rnorm(1,0,1)<y_1)
      beta_0<-beta_0+(1-as.numeric(f(0)+rnorm(1,0,1)<y_1))
    }
    if((2==k)){
      N_1<-N_1+1
      alpha_1<-alpha_1+as.numeric(f(1)+rnorm(1,0,1)<y_1)
      beta_1<-beta_1+(1-as.numeric(f(1)+rnorm(1,0,1)<y_1))
    }
    if((3==k)){
      N_2<-N_2+1
      alpha_2<-alpha_2+as.numeric(f(2)+rnorm(1,0,1)<y_1)
      beta_2<-beta_2+(1-as.numeric(f(2)+rnorm(1,0,1)<y_1))
    }
    
    #  kap<-1.000001*kap
    
    RTH1[ite,t]<-(N_0+N_2-2*N)
    
  }
}

tikz('tikz2.tex',width = 3.5, height = 3)





plot(apply(RTH1,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(RTH1,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3)


dev.off() 

plot(apply(RTH1,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(apply(RTH2,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(apply(RTH3,2,mean),type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=4,xaxt="n",yaxt="n")


