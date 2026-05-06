U<-rnorm(100000,0,1)
f<-function(x){
  t<-x
  -t^2-t+1
}
#Y<--1*f(1)+U
y_1<-0
y_2<--1
#y_1<-0
#y_2<--2
1-min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))-
  min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))-
  min(mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(3)+U>y_1)),mean(as.numeric(f(3)+U>y_2))-mean(as.numeric(f(3)+U>y_1)))
min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))
min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))
min(mean(as.numeric(f(2)+U>y_1))-mean(as.numeric(f(3)+U>y_1)),mean(as.numeric(f(3)+U>y_2))-mean(as.numeric(f(3)+U>y_1)))



T<-10000
ITE<-100
N<-1
#N<-100

R<-matrix(0,3,T)


N0v<-matrix(0,ITE,3)
N1v<-matrix(0,ITE,3)
N2v<-matrix(0,ITE,3)
N3v<-matrix(0,ITE,3)

#mm<-c(1,0.1,0.01)

mm<-c(0.5,0.05,0.005)



for(ite in 1:ITE){
  for(m in 1:3){
    
    kap<-mm[m]
    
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
      
      g_0<-1-min(ph_01-ph_11,ph_12-ph_11)-min(ph_11-ph_21,ph_22-ph_21)-min(ph_21-ph_31,ph_32-ph_31)+sqrt(2*log(t)*(1/N_0+1/N_1+1/N_2+1/N_3))
      g_1<-min(ph_01-ph_11,ph_12-ph_11)+sqrt(2*log(t)*(1/N_0+1/N_1))
      g_2<-min(ph_11-ph_21,ph_22-ph_21)+sqrt(2*log(t)*(1/N_1+1/N_2))
      g_3<-min(ph_21-ph_31,ph_32-ph_31)+sqrt(2*log(t)*(1/N_2+1/N_3))
      
      k<-which.max(c(g_0,g_1,g_2,g_3))
      
      kap0<-kap*(N_0+N_1+N_2+N_3)/log(t)
      kap1<-kap*(N_0+N_1)/log(t)
      kap2<-kap*(N_1+N_2)/log(t)
      kap3<-kap*(N_2+N_3)/log(t)
      
      a<-runif(1,0,3)
      
      u<-rnorm(1,0,1)
      
      if((1==k)&&(N_0<kap0*(N_2+N_1+N_3))){
        N_0<-N_0+1
        ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
        ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
      }
      else if((1==k)&&(N_0>=kap0*(N_2+N_1+N_3))&&(a>0)&&(a<1)){
        N_1<-N_1+1
        ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
        ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
      }
      else if((1==k)&&(N_0>=kap0*(N_2+N_1+N_3))&&(a>1)&&(a<2)){
        N_2<-N_2+1
        ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
        ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
      }
      else if((1==k)&&(N_0>=kap0*(N_2+N_1+N_3))&&(a>2)&&(a<3)){
        N_3<-N_3+1
        ph_31<-((N_3-1)/N_3)*ph_31+(1/N_3)*as.numeric(f(3)+u>y_1)
        ph_32<-((N_3-1)/N_3)*ph_32+(1/N_3)*as.numeric(f(3)+u>y_2)
      }
      else if((2==k)&&(N_1<kap1*N_0)){
        N_1<-N_1+1
        ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
        ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
      }
      else if((2==k)&&(N_1>=kap1*N_0)){
        N_0<-N_0+1
        ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
        ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
      }
      else if((3==k)&&(N_2<kap2*N_1)){
        N_2<-N_2+1
        ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
        ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
      }
      else if((3==k)&&(N_2>=kap2*N_1)){
        N_1<-N_1+1
        ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
        ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
      }
      
      else if((4==k)&&(N_3<kap3*N_2)){
        N_3<-N_3+1
        ph_31<-((N_3-1)/N_3)*ph_31+(1/N_3)*as.numeric(f(3)+u>y_1)
        ph_32<-((N_3-1)/N_3)*ph_32+(1/N_3)*as.numeric(f(3)+u>y_2)
      }
      else if((4==k)&&(N_3>=kap2*N_2)){
        N_2<-N_2+1
        ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
        ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
      }
      
      
      R[m,t]<-R[m,t]+(N_1+N_2+N_3-2*N)/ITE
      #R[m,t]<-R[m,t]+(N_0+N_2-2*N)/ITE
      
    }
  }
}


c(ph_01,ph_11,ph_21,ph_02,ph_12,ph_22)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)

N0v[ite,m]<-N_0
N1v[ite,m]<-N_1
N2v[ite,m]<-N_2
N3v[ite,m]<-N_3


plot(R[3,],type="l")
plot(R[2,],type="l")
plot(R[1,],type="l")


C1<-numeric(ITE)
for(ite in 1:ITE){
  C1[ite]<-as.numeric(which.max(c(N0v[ite,1],N1v[ite,1],N2v[ite,1],N3v[ite,1]))==1)
}
mean(C1)
C2<-numeric(ITE)
for(ite in 1:ITE){
  C2[ite]<-as.numeric(which.max(c(N0v[ite,2],N1v[ite,2],N2v[ite,2],N3v[ite,1]))==1)
}
mean(C2)
C3<-numeric(ITE)
for(ite in 1:ITE){
  C3[ite]<-as.numeric(which.max(c(N0v[ite,3],N1v[ite,3],N2v[ite,3],N3v[ite,1]))==1)
}
mean(C3)


tikz('tikz2_4.tex',width = 3.5, height = 3)

plot(R[1,10*(1:1000)],type="l",ylim=c(0,1500),xlab="",ylab="",col=2, lty=1, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(R[2,10*(1:1000)],type="l",ylim=c(0,1500),xlab="",ylab="",col=3,lty=2, lwd=1, xaxt="n",yaxt="n")
par(new=T)
plot(R[3,10*(1:1000)],type="l",ylim=c(0,1500),xlab="",ylab="", col=4,lty=3, lwd=1, xaxt="n")
axis(side=1,at=c(0,200,400,600,800,1000),labels=c(0,2000,4000,6000,8000,10000))
legend(2, 1500, legend=c("kap=1","kap=0.1","kap=0.01"), col=c("red","green","blue"), lty=c(1,2,3), cex=0.8)

dev.off() 
