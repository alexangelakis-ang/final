

load("cases_pred.rda") #load cases dataframe
load("synthetic_covar_pred.rda") #load covariates dataframe


statpo_pred <- malaria_model1(m_U, dt,cases=cases111,covar=covarnew1)


params<-res$result[1,3:262]
coef(statpo_pred) <- params
pfout<- bpfilter(
  statpo_pred, Np = 5000,
  block_size = 1,save_states=TRUE
)



S0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['S1',]
S0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['S2',]
S0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['S3',]
S0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['S4',]
S0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['S5',]
S0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['S6',]
S0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['S7',]
S0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['S8',]
S0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['S9',]
S0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['S10',]

E0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['E1',]
E0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['E2',]
E0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['E3',]
E0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['E4',]
E0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['E5',]
E0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['E6',]
E0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['E7',]
E0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['E8',]
E0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['E9',]
E0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['E10',]



I0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['I1',]
I0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['I2',]
I0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['I3',]
I0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['I4',]
I0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['I5',]
I0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['I6',]
I0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['I7',]
I0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['I8',]
I0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['I9',]
I0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['I10',]

A0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['A1',]
A0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['A2',]
A0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['A3',]
A0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['A4',]
A0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['A5',]
A0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['A6',]
A0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['A7',]
A0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['A8',]
A0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['A9',]
A0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['A10',]


CI0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['CI1',]
CI0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['CI2',]
CI0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['CI3',]
CI0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['CI4',]
CI0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['CI5',]
CI0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['CI6',]
CI0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['CI7',]
CI0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['CI8',]
CI0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['CI9',]
CI0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['CI10',]



K0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['K1',]
K0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['K2',]
K0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['K3',]
K0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['K4',]
K0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['K5',]
K0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['K6',]
K0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['K7',]
K0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['K8',]
K0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['K9',]
K0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['K10',]


F0_1  <- pfout@saved.states[[length(pfout@saved.states)]]['F1',]
F0_2  <- pfout@saved.states[[length(pfout@saved.states)]]['F2',]
F0_3  <- pfout@saved.states[[length(pfout@saved.states)]]['F3',]
F0_4  <- pfout@saved.states[[length(pfout@saved.states)]]['F4',]
F0_5  <- pfout@saved.states[[length(pfout@saved.states)]]['F5',]
F0_6  <- pfout@saved.states[[length(pfout@saved.states)]]['F6',]
F0_7  <- pfout@saved.states[[length(pfout@saved.states)]]['F7',]
F0_8  <- pfout@saved.states[[length(pfout@saved.states)]]['F8',]
F0_9  <- pfout@saved.states[[length(pfout@saved.states)]]['F9',]
F0_10  <- pfout@saved.states[[length(pfout@saved.states)]]['F10',]



totpop1  <- S0_1[1] + E0_1[1] + I0_1[1] + A0_1[1] + CI0_1[1]
totpop2  <- S0_2[1] + E0_2[1] + I0_2[1] + A0_2[1] + CI0_2[1]
totpop3  <- S0_3[1] + E0_3[1] + I0_3[1] + A0_3[1] + CI0_3[1]
totpop4  <- S0_4[1] + E0_4[1] + I0_4[1] + A0_4[1] + CI0_4[1]
totpop5  <- S0_5[1] + E0_5[1] + I0_5[1] + A0_5[1] + CI0_5[1]
totpop6  <- S0_6[1] + E0_6[1] + I0_6[1] + A0_6[1] + CI0_6[1]
totpop7  <- S0_7[1] + E0_7[1] + I0_7[1] + A0_7[1] + CI0_7[1]
totpop8  <- S0_8[1] + E0_8[1] + I0_8[1] + A0_8[1] + CI0_8[1]
totpop9  <- S0_9[1] + E0_9[1] + I0_9[1] + A0_9[1] + CI0_9[1]
totpop10  <- S0_10[1] + E0_10[1] + I0_10[1] + A0_10[1] + CI0_10[1]




S0_1 <- S0_1/totpop1
S0_2 <- S0_2/totpop2
S0_3 <- S0_3/totpop3
S0_4 <- S0_4/totpop4
S0_5 <- S0_5/totpop5
S0_6 <- S0_6/totpop6
S0_7 <- S0_7/totpop7
S0_8 <- S0_8/totpop8
S0_9 <- S0_9/totpop9
S0_10 <- S0_10/totpop10



E0_1 <- E0_1/totpop1
E0_2 <- E0_2/totpop2
E0_3 <- E0_3/totpop3
E0_4 <- E0_4/totpop4
E0_5 <- E0_5/totpop5
E0_6 <- E0_6/totpop6
E0_7 <- E0_7/totpop7
E0_8 <- E0_8/totpop8
E0_9 <- E0_9/totpop9
E0_10 <- E0_10/totpop10



I0_1 <- I0_1/totpop1
I0_2 <- I0_2/totpop2
I0_3 <- I0_3/totpop3
I0_4 <- I0_4/totpop4
I0_5 <- I0_5/totpop5
I0_6 <- I0_6/totpop6
I0_7 <- I0_7/totpop7
I0_8 <- I0_8/totpop8
I0_9 <- I0_9/totpop9
I0_10 <- I0_10/totpop10


A0_1 <- A0_1/totpop1
A0_2 <- A0_2/totpop2
A0_3 <- A0_3/totpop3
A0_4 <- A0_4/totpop4
A0_5 <- A0_5/totpop5
A0_6 <- A0_6/totpop6
A0_7 <- A0_7/totpop7
A0_8 <- A0_8/totpop8
A0_9 <- A0_9/totpop9
A0_10 <- A0_10/totpop10


CI0_1 <- CI0_1/totpop1
CI0_2 <- CI0_2/totpop2
CI0_3 <- CI0_3/totpop3
CI0_4 <- CI0_4/totpop4
CI0_5 <- CI0_5/totpop5
CI0_6 <- CI0_6/totpop6
CI0_7 <- CI0_7/totpop7
CI0_8 <- CI0_8/totpop8
CI0_9 <- CI0_9/totpop9
CI0_10 <- CI0_10/totpop10


params <- result[2,3:262]
simT<-NULL
for(i in 1:1000){
  params[c('S_01','S_02','S_03','S_04','S_05','S_06','S_07','S_08','S_09','S_010')] <-c(S0_1[i],S0_2[i],S0_3[i],S0_4[i],S0_5[i],S0_6[i],S0_7[i],S0_8[i],S0_9[i],S0_10[i])
  params[c('E_01','E_02','E_03','E_04','E_05','E_06','E_07','E_08','E_09','E_010')]<-c(E0_1[i],E0_2[i],E0_3[i],E0_4[i],E0_5[i],E0_6[i],E0_7[i],E0_8[i],E0_9[i],E0_10[i])
  params[c('I_01','I_02','I_03','I_04','I_05','I_06','I_07','I_08','I_09','I_010')]<-c(I0_1[i],I0_2[i],I0_3[i],I0_4[i],I0_5[i],I0_6[i],I0_7[i],I0_8[i],I0_9[i],I0_10[i])
  params[c('A_01','A_02','A_03','A_04','A_05','A_06','A_07','A_08','A_09','A_010')]<-c(A0_1[i],A0_2[i],A0_3[i],A0_4[i],A0_5[i],A0_6[i],A0_7[i],A0_8[i],A0_9[i],A0_10[i])
  params[c('CI_01','CI_02','CI_03','CI_04','CI_05','CI_06','CI_07','CI_08','CI_09','CI_010')]<-c(CI0_1[i],CI0_2[i],CI0_3[i],CI0_4[i],CI0_5[i],CI0_6[i],CI0_7[i],CI0_8[i],CI0_9[i],CI0_10[i])
  params[c('K_01','K_02','K_03','K_04','K_05','K_06','K_07','K_08','K_09','K_010')]<-c(K0_1[i],K0_2[i],K0_3[i],K0_4[i],K0_5[i],K0_6[i],K0_7[i],K0_8[i],K0_9[i],K0_10[i])
  params[c('F_01','F_02','F_03','F_04','F_05','F_06','F_07','F_08','F_09','F_010')]<-c(F0_1[i],F0_2[i],F0_3[i],F0_4[i],F0_5[i],F0_6[i],F0_7[i],F0_8[i],F0_9[i],F0_10[i])
  sim <- simulate(statpopre,params=params)
  aa1<- sim@data
  tot_mal <- c(aa1)
  simT <- cbind(simT,tot_mal )
}

casesnew1=arrange(casesnew1,time,villcode)
casesnew1$mean <-  apply(simT, 1, function(x){mean(x, na.rm = T)}) 
casesnew1$var <- apply(simT, 1, function(x){var(x, na.rm = T)})
casesnew1$median <- apply(simT, 1, function(x){median(x, na.rm = T)})
casesnew1$qtLow <- apply(simT, 1, function(x){quantile(x,probs = 0.1, na.rm = T)})
casesnew1$qtHigh<-apply(simT,1, function(x){quantile(x,probs = 0.9, na.rm = T)})


