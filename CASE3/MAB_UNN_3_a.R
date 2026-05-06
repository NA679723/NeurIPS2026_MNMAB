U<-rnorm(100000,0,1)
f<-function(x){
  -x^2-x+1
}
#Y<--1*f(1)+U
#y_1<-0
#y_2<--1
y_1<-0
y_2<--2
1-min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))-
  min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))
min(mean(as.numeric(f(0)+U>y_1))-mean(as.numeric(f(1)+U>y_1)),mean(as.numeric(f(1)+U>y_2))-mean(as.numeric(f(1)+U>y_1)))
min(mean(as.numeric(f(1)+U>y_1))-mean(as.numeric(f(2)+U>y_1)),mean(as.numeric(f(2)+U>y_2))-mean(as.numeric(f(2)+U>y_1)))



T<-10000
ITE<-100
N<-10
#N<-100

R<-matrix(0,3,T)



#mm<-c(1,0.1,0.01)

mm<-c(1,0.1,0.01)



for(ite in 1:ITE){
  for(m in 1:3){
    
    kap<-mm[m]
    
    U<-rnorm(N,0,1)
    
    ph_01<-mean(as.numeric(f(0)+U>y_1))
    ph_11<-mean(as.numeric(f(1)+U>y_1))
    ph_21<-mean(as.numeric(f(2)+U>y_1))
    ph_02<-mean(as.numeric(f(0)+U>y_2))
    ph_12<-mean(as.numeric(f(1)+U>y_2))
    ph_22<-mean(as.numeric(f(2)+U>y_2))
    
    N_0<-N
    N_1<-N
    N_2<-N
    
    
    
    for(t in 1:T){
      
      g_0<-1-min(ph_01-ph_11,ph_12-ph_11)-min(ph_11-ph_21,ph_22-ph_21)+sqrt(2*log(t)*(1/N_0+1/N_1+1/N_2))
      g_1<-min(ph_01-ph_11,ph_12-ph_11)+sqrt(2*log(t)*(1/N_0+1/N_1))
      g_2<-min(ph_11-ph_21,ph_22-ph_21)+sqrt(2*log(t)*(1/N_1+1/N_2))
      
      k<-which.max(c(g_0,g_1,g_2))
      
      kap0<-kap*(N_0+N_1+N_2)/log(t)
      kap1<-kap*(N_0+N_1)/log(t)
      kap2<-kap*(N_1+N_2)/log(t)
      
      a<-rnorm(1,0,1)
      
      u<-rnorm(1,0,1)
      
      if((1==k)&&(N_0<kap0*(N_2+N_1))){
        N_0<-N_0+1
        ph_01<-((N_0-1)/N_0)*ph_01+(1/N_0)*as.numeric(f(0)+u>y_1)
        ph_02<-((N_0-1)/N_0)*ph_02+(1/N_0)*as.numeric(f(0)+u>y_2)
      }
      else if((1==k)&&(N_0>=kap0*(N_2+N_1))&&(a>0)){
        N_1<-N_1+1
        ph_11<-((N_1-1)/N_1)*ph_11+(1/N_1)*as.numeric(f(1)+u>y_1)
        ph_12<-((N_1-1)/N_1)*ph_12+(1/N_1)*as.numeric(f(1)+u>y_2)
      }
      else if((1==k)&&(N_0>=kap0*(N_2+N_1))&&(a<=0)){
        N_2<-N_2+1
        ph_21<-((N_2-1)/N_2)*ph_21+(1/N_2)*as.numeric(f(2)+u>y_1)
        ph_22<-((N_2-1)/N_2)*ph_22+(1/N_2)*as.numeric(f(2)+u>y_2)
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
      
      
      #R[m,t]<-R[m,t]+(N_1+N_2-2*N)/ITE
      
      R[m,t]<-R[m,t]+(N_0+N_2-2*N)/ITE
      
    }
  }
}


c(ph_01,ph_11,ph_21,ph_02,ph_12,ph_22)
c(g_0,g_1,g_2)
c(N_0,N_1,N_2)


plot(R[3,],type="l")
plot(R[2,],type="l")
plot(R[1,],type="l")

