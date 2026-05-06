U<-rnorm(100000,0,1)
f<-function(x){
  0.01*(-x^2-x)+1
}
#Y<--1*f(1)+U
#y_1<-0
#y_2<--1
y_1<-0
y_2<--0.01


1-min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))-
  min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))
min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))
min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))




T<-10000
ITE<-100
Ni<-1


K<-30

R1<-matrix(0,ITE,T)
R2<-matrix(0,ITE,T)
R3<-matrix(0,ITE,T)
#N<-100

R<-matrix(0,3,T)



#mm<-c(1,0.1,0.01)

mm<-c(1,0.1,0.01)


ph1<-numeric(K)
ph2<-numeric(K)

N<-numeric(K)

for(ite in 1:ITE){
for(m in 1:3){
  
  kapt<-mm[m]
  
  U<-rnorm(Ni,0,1)

  
  
  for(k in 1:(K+1)){
    ph1[k]<-mean(as.numeric(f(k-1)+U>y_1))
  }
  
  for(k in 1:(K+1)){
    ph2[k]<-mean(as.numeric(f(k-1)+U>y_2))
  }
  
#ph_01<-mean(as.numeric(f(0)+U>y_1))
#ph_11<-mean(as.numeric(f(1)+U>y_1))
#ph_21<-mean(as.numeric(f(2)+U>y_1))
#ph_02<-mean(as.numeric(f(0)+U>y_2))
#ph_12<-mean(as.numeric(f(1)+U>y_2))
#ph_22<-mean(as.numeric(f(2)+U>y_2))
  
  for(k in 1:(K+1)){
    N[k]<-Ni
  }
  
  
#N_0<-N
#N_1<-N
#N_2<-N

  
  g<-numeric(K)
  kap<-numeric(K)

for(t in 1:T){
  
  g[1]<-1
  for(k in 2:(K+1)){
  g[1]<--min(ph1[k-1]-ph1[k],ph2[k]-ph1[k])
  }
  g[1]<-g[1]+sqrt(2*log(t)*(sum(1/N)))
  
  for(k in 2:(K+1)){
    g[k]<-min(ph1[k-1]-ph1[k],ph2[k]-ph1[k])+sqrt(2*log(t)*(1/N[k-1]+1/N[k]))
  }
  
  
#  g_0<-1-min(ph_01-ph_11,ph_12-ph_11)-min(ph_11-ph_21,ph_22-ph_21)+sqrt(2*log(t)*(1/N_0+1/N_1+1/N_2))
 # g_1<-min(ph_01-ph_11,ph_12-ph_11)+sqrt(2*log(t)*(1/N_0+1/N_1))
#  g_2<-min(ph_11-ph_21,ph_22-ph_21)+sqrt(2*log(t)*(1/N_1+1/N_2))
  
  
  kd<-which.max(g)
  #k<-which.max(c(g_0,g_1,g_2))
  
  kap[1]<-max(kapt*(sum(N)/log(t)),0)
  for(k in 2:(K+1)){
    kap[k]<-max(kapt*((N[k]+N[k-1])/log(t)),0)
  }
  
  
  
  
  a<-rnorm(1,0,1)
  u<-rnorm(1,0,1)
  
  
  
  if((1==kd)&&(N[1]>=kap[1]*sum(N))){
    N[K+1]<-N[K+1]+1
    ph1[K+1]<-((N[K+1]-1)/N[K+1])*ph1[K+1]+(1/N[K+1])*as.numeric(f(K)+rnorm(1,0,1)>y_1)
    ph2[K+1]<-((N[K+1]-1)/N[K+1])*ph2[K+1]+(1/N[K+1])*as.numeric(f(K)+rnorm(1,0,1)>y_2)
  }else if((1==kd)&&(N[1]<kap[1]*N[K+1])){
    N[1]<-N[1]+1
    ph1[1]<-((N[1]-1)/N[1])*ph1[1]+(1/N[1])*as.numeric(f(0)+rnorm(1,0,1)>y_1)
    ph2[1]<-((N[1]-1)/N[1])*ph2[1]+(1/N[1])*as.numeric(f(0)+rnorm(1,0,1)>y_2)
  }
  
  for(k in 2:(K+1)){
    if((k==kd)&&(N[k]>=kap[k]*N[k])){
      N[k-1]<-N[k-1]+1
      ph1[k-1]<-((N[k-1]-1)/N[k-1])*ph1[k-1]+(1/N[k-1])*as.numeric(f(k-2)+rnorm(1,0,1)>y_1)
      ph2[k-1]<-((N[k-1]-1)/N[k-1])*ph2[k-1]+(1/N[k-1])*as.numeric(f(k-2)+rnorm(1,0,1)>y_2)
    }else if((k==kd)&&(N[k]<kap[k]*N[k])){
      N[k]<-N[k]+1
      ph1[k]<-((N[k]-1)/N[k])*ph1[k]+(1/N[k])*as.numeric(f(k-1)+rnorm(1,0,1)>y_1)
      ph2[k]<-((N[k]-1)/N[k])*ph2[k]+(1/N[k])*as.numeric(f(k-1)+rnorm(1,0,1)>y_2)
    }
  }
  
  
  #if((1==k)&&(N_0<kap0*(N_2+N_1))){
  #  N_0<-N_0+1
  #  ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
  #  ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
  #}
  #else if((1==k)&&(N_0>=kap0*(N_2+N_1))&&(a>0)){
  #  N_1<-N_1+1
  #  ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
  #  ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
  #}
  #else if((1==k)&&(N_0>=kap0*(N_2+N_1))&&(a<=0)){
  #  N_2<-N_2+1
  #  ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
  #  ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
  #  }
  #else if((2==k)&&(N_1<kap1*N_0)){
  #  N_1<-N_1+1
  #  ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
  #  ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
  #}
  #else if((2==k)&&(N_1>=kap1*N_0)){
  #  N_0<-N_0+1
  #  ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
  #  ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
  #}
  #else if((3==k)&&(N_2<kap2*N_1)){
  #  N_2<-N_2+1
  #  ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
  #  ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
  #}
  #else if((3==k)&&(N_2>=kap2*N_1)){
  #  N_1<-N_1+1
  #  ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
  #  ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
  #}
  
  
  
  if(m==1){
    R1[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  if(m==2){
    R2[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  if(m==3){
    R3[ite,t]<-(sum(N)-N[1]-(K+1)*Ni)
  }
  
  
#  R[m,t]<-R[m,t]+(N_1+N_2-2*N)/ITE
  
  #R[m,t]<-R[m,t]+(N_0+N_2-2*N)/ITE
  
}
}
}


c(ph_01,ph_11,ph_21,ph_02,ph_12,ph_22)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)


plot(R[3,],type="l")
plot(R[2,],type="l")
plot(R[1,],type="l")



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

