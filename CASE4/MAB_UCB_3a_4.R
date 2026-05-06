
library(tikzDevice)
library(tictoc)


U<-rnorm(10000,0,1)
f<-function(x){
  -x^2-x+1
}
#Y<--1*f(1)+U
#y_1<-0
#y_2<--1

mean(as.numeric(f(0)+U>y_2))-mean(as.numeric(f(0)+U>y_1))
mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1))
mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1))
mean(as.numeric(f(3)+U>y_2))-mean(as.numeric(f(3)+U>y_1))





T<-10000
ITE<-100



R2<-numeric(T)

R2a<-numeric(T)

for(ite in 1:ITE){
  
  
  U<-rnorm(N,0,1)
  
  ph_01<-mean(as.numeric(f(0)+U>y_1))
  ph_11<-mean(as.numeric(f(1)+U>y_1))
  ph_21<-mean(as.numeric(f(2)+U>y_1))
  ph_31<-mean(as.numeric(f(3)+U>y_1))
  ph_02<-mean(as.numeric(f(0)+U>y_2))
  ph_12<-mean(as.numeric(f(1)+U>y_2))
  ph_22<-mean(as.numeric(f(2)+U>y_2))
  ph_32<-mean(as.numeric(f(3)+U>y_2))
  
  N_0<-N
  N_1<-N
  N_2<-N
  N_3<-N
  
  
  
  
  for(t in 1:T){
    
    g_0<-ph_02-ph_01+sqrt(2*log(t)*(1/N_0))
    g_1<-ph_12-ph_11+sqrt(2*log(t)*(1/N_1))
    g_2<-ph_22-ph_21+sqrt(2*log(t)*(1/N_2))
    g_3<-ph_32-ph_31+sqrt(2*log(t)*(1/N_3))
    
    k<-which.max(c(g_0,g_1,g_2,g_3))
    
    a<-rnorm(1,0,1)
    u<-rnorm(1,0,1)
    
    if(1==k){
      N_0<-N_0+1
      ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
      ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
    }
    if(2==k){
      N_1<-N_1+1
      ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
      ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
    }
    if(3==k){
      N_2<-N_2+1
      ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
      ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
    }
    if(4==k){
      N_3<-N_3+1
      ph_31<-((N_3-1)/N_3)*ph_31+(1/N_3)*as.numeric(f(3)+u>y_1)
      ph_32<-((N_3-1)/N_3)*ph_32+(1/N_3)*as.numeric(f(3)+u>y_2)
    }
    
    R2[t]<-R2[t]+(N_1+N_2+N_3-2*N)/ITE
    
    R2a[t]<-R2a[t]+(N_0+N_2+N_3-2*N)/ITE
    
    #R2[t]<-R2[t]+(N_0+N_2+N_3-2*N)/ITE
    
  }
}


c(ph_0,ph_1,ph_2)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)


tikz('tikz24.tex',width = 3.5, height = 3)


plot(R2,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(R2a,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(RTH,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=4,xaxt="n",yaxt="n")
par(new=T)
plot(R[1,],type="l",ylim=c(0,5000),xlab="",ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(R[2,],type="l",ylim=c(0,5000),xlab="",ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(R[3,],type="l",ylim=c(0,5000),xlab="",ylab="",col=4)


dev.off() 



plot(R2,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(R2a,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(RTH,type="l",ylim=c(0,5000),xlab="",lty=4,ylab="",col=4,xaxt="n",yaxt="n")
par(new=T)
plot(R[1,],type="l",ylim=c(0,5000),xlab="",ylab="",col=2,xaxt="n",yaxt="n")
par(new=T)
plot(R[2,],type="l",ylim=c(0,5000),xlab="",ylab="",col=3,xaxt="n",yaxt="n")
par(new=T)
plot(R[3,],type="l",ylim=c(0,5000),xlab="",ylab="",col=4)
