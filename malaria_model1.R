malaria_model1<-function(U=10,dt=1/365){
  
  
  to_C_array <- function(v)paste0("{",paste0(v,collapse=","),"}")
  v_by_g_C_rows <- apply(v_by_g,1,to_C_array)
  v_by_g_C_array <- to_C_array(v_by_g_C_rows)
  v_by_g_C <- Csnippet(paste0("const double v_by_g[",U,"][",U,"] = ",v_by_g_C_array,"; "))
  
  
  unit_statenames <- c('S','E','I','A','CI','K','F','H','err','W')
  statenames <- paste0(rep(unit_statenames,each=U),1:U)
  
  covarnames <- paste0(rep(c("temperaturen","rainfallen","bednetsnshared","population","tau","Birth","migrate_in","migrate_out","Death"),each=U),1:U)
  
  
  ms_rprocess <-  Csnippet("
      int u;
      int v;
      double rate[18], trans[18];
      double *S = &S1;
      double *E = &E1;
      double *I = &I1;
      double *A = &A1;
      double *CI = &CI1;
      double *K = &K1;
      double *F = &F1;
      double *H = &H1;
      double *W = &W1;
      const double *population = &population1;
      const double *temperaturen = &temperaturen1;
      const double *rainfallen = &rainfallen1;
      const double *bednetsnshared = &bednetsnshared1;
      const double *season1 = &season11;
      const double *season2 = &season21;
      const double *season3 = &season31;
      const double *season4 = &season41;
      const double *season5 = &season51;
      const double *season6 = &season61;
      const double *tau = &tau1;
      const double *muEI = &muEI1;
      const double *muIS = &muIS1;
      const double *muIA = &muIA1;
      const double *muACI = &muACI1;
      const double *muCIS = &muCIS1;
      const double *sigPRO = &sigPRO1;
      const double *rho = &rho1;
      const double *bT = &bT1;
      const double *bR = &bR1;
      const double *bB = &bB1;
      const double *ba= &ba1;
      const double *bb = &bb1;
      const double *bc = &bc1;
      const double *bd = &bd1;
      const double *be = &be1;
      const double *bf = &bf1;
      const double *q = &q1; 
      const double *c = &c1;
      const double *Birth = &Birth1;
      const double *migrate_in = &migrate_in1;
      const double *migrate_out = &migrate_out1;
      const double *Death = &Death1;
      double betaIN;
      double dW;
      double foi1;
      double foi;
      double foi2;
      double births;
      double *err=&err1;

      
      for (u=0; u<U; u++  ){
  
  S[u] = S[u]>0 ? floor(S[u]): 0;
  E[u] = E[u]>0 ? floor(E[u]): 0;
  I[u] = I[u]>0 ? floor(I[u]): 0;
  A[u] = A[u]>0 ? floor(A[u]): 0;
  CI[u] = CI[u]>0 ? floor(CI[u]): 0;
  
  }
  
  
      
      for (u=0; u<U; u++ ){
      
       betaIN = exp(ba[u]*season1[u]+bb[u]*season2[u]+bc[u]*season3[u]+bd[u]*season4[u]+be[u]*season5[u]+bf[u]*season6[u] + bT[u]*temperaturen[u] + bR[u]*rainfallen[u] + bB[u]*bednetsnshared[u] ); // Temperature   Rainfall 
       
       // gamma white noise
    dW = rgammawn(sigPRO[u],dt);
    

 
       foi1 = ((I[u] + q[u]*A[u])/population[u]);
      foi2=0;  
  for (v=0; v < U ; v++  ) {
    if (v!=u){
   
        foi2  += ((100 * v_by_g[u][v]) * ((I[v]+q[v]*A[v])/population[v] - (I[u]+q[u]*A[u])/population[u]))/population[u];
    }
  }
  
  foi = (foi1 + foi2)*betaIN*dW/dt;
  
  

   
    // compute transition numbers 
  births = (Birth[u]*dt)/population[u]; // Birth rate!
  


  
  rate[0]=migrate_in[u]/population[u];
  rate[1]= F[u];
  rate[2]=(Death[u] + migrate_out[u])/population[u];
  rate[3]=migrate_in[u]/population[u];
  rate[4]=muEI[u];
  rate[5]=(Death[u] + migrate_out[u])/population[u];
  rate[6]=migrate_in[u]/population[u];
  rate[7]=muIS[u];
  rate[8]=muIA[u];
  rate[9]=(Death[u] + migrate_out[u])/population[u];
  rate[10]=migrate_in[u]/population[u];
  rate[11]= muACI[u];
  rate[12]=(Death[u] + migrate_out[u])/population[u];
  rate[13]=migrate_in[u]/population[u];
  rate[14]=muCIS[u];
  rate[15]=c[u]*F[u];
  rate[16]=(Death[u] + migrate_out[u])/population[u];

  
  reulermultinom(3,S[u],&rate[0],dt,&trans[0]);
  reulermultinom(3,E[u],&rate[3],dt,&trans[3]);
  reulermultinom(4,I[u],&rate[6],dt,&trans[6]);
  reulermultinom(3,A[u],&rate[10],dt,&trans[10]);
  reulermultinom(4,CI[u],&rate[13],dt,&trans[13]);

  
  S[u] += births + trans[0] - trans[2] +trans[7] + trans[14] - trans[1];
  E[u] += trans[3] + trans[1] - trans[4] -trans[5];
  I[u] += trans[6] + trans[4] - trans[7] - trans[8] -trans[9];
  A[u] += trans[10] +trans[8] - trans[11] - trans[12] + trans[15];
  CI[u] += trans[13] - trans[14] - trans[15] - trans[16] + trans[11];
  H[u]  += rho[u]*trans[4];
  K[u]  += ((foi-K[u])/(tau[u]/2.0))*dt;
  F[u]  += ((K[u]-F[u])/(tau[u]/2.0))*dt;
  W[u]+= (dW-dt)/sigPRO[u];
  
      

     // track errors
if (S[u] < 0.0) { err[u] -= S[u]; S[u]=0.0; }
if (E[u] < 0.0) { err[u] -= E[u]; E[u]=0.0; }
if (I[u] < 0.0) { err[u] -= I[u]; I[u]=0.0; }
if (A[u] < 0.0) { err[u] -= A[u]; A[u]=0.0; }
if (CI[u] < 0.0) { err[u] -= CI[u]; CI[u]=0.0; }
if (K[u] < 0.0) { err[u] -= K[u]; K[u]=0.0; }
if (F[u] < 0.0) { err[u] -= F[u]; F[u]=0.0; }

  }



  ")
  
  
  
  rmeas <- Csnippet("
  int u;
  const double *H = &H1;
  const double *sigOBS = &sigOBS1;
  double *tot_mal= &tot_mal1;
  double tol = 1.0e-18;
  double size;
  for (u=0; u<U; u++  ){
  size = 1.0/sigOBS[u]/sigOBS[u];
  tot_mal[u] = rnbinom_mu(size,H[u] + tol);
  if (tot_mal[u]>0.0){
   tot_mal[u] = nearbyint(tot_mal[u]);
  } else {
  tot_mal[u]= 0.0;
  }
  }
  
  ")
  
  dmeas <- Csnippet("
  int u;
  const double *tot_mal= &tot_mal1;
  const double *sigOBS = &sigOBS1;
  const double *H=&H1;
  double size;
  double tol = 1.0e-18;
  lik = 0;
  
  for (u=0; u<U; u++  ){
  size = 1.0/sigOBS[u]/sigOBS[u];
  
   if (ISNA(tot_mal[u])){
    lik += (give_log) ? 0 : 1;
  }else {
  lik  += dnbinom_mu(tot_mal[u],size,H[u]+tol,give_log) +tol;
 }
  
}
 
  
  ")
  
  
  dunit_measure <- Csnippet("
  double size;
  double tol = 1.0e-18;
  const double *sigOBS = &sigOBS1;
  size = 1.0/sigOBS[u]/sigOBS[u];
   if (ISNA(tot_mal)){
    lik = (give_log) ? 0 : 1;
  }else {
  lik = dnbinom_mu(tot_mal,size,H + tol,give_log) +tol;
  }

    ")
  
  eunit_measure<- Csnippet("

  ey= H;
                           ")
  
  
  vunit_measure <- Csnippet("
  double m1;
  double size;
  double tol = 1.0e-18;
  const double *sigOBS = &sigOBS1;
  size = 1.0/sigOBS[u]/sigOBS[u];
  m1=H  + tol;
  vc= (m1+ size)*m1/size;
  
  ")
  
  initlz <- Csnippet("
    int u;
    double *S = &S1;
    double *E = &E1;
    double *I = &I1;
    double *A = &A1;
    double *CI = &CI1;
    double *K = &K1;
    double *F = &F1;
    double *H = &H1;
    double *W = &W1;
    double *err = &err1;
    double m;
    const double *S_0=&S_01;
    const double *E_0=&E_01;
    const double *I_0=&I_01;
    const double *A_0=&A_01;
    const double *CI_0=&CI_01;
    const double *K_0=&K_01;
    const double *F_0=&F_01;
    const double *population = &population1;
                 for (u=0; u<U; u++  ){
                     m =population[u]/(S_0[u]+I_0[u]+E_0[u]+A_0[u]+CI_0[u]);
                    S[u] = nearbyint(m*S_0[u]);
                    E[u] = nearbyint(m*E_0[u]);
                    I[u] = nearbyint(m*I_0[u]);
                    A[u] = nearbyint(m*A_0[u]);
                    CI[u] = nearbyint(m*CI_0[u]);
                    K[u]= K_0[u];
                    F[u]=F_0[u];
                     H[u] = 0;
                     W[u] = 0;
                    err[u] = 0;
                 }
                     ")
  
  
  
  m_globals <- Csnippet(
    paste(v_by_g_C, sep = ";\n")
  )
  
  m_statenames <- paste0(rep(unit_statenames,each=U),1:U)
  ms_IVPnames <- paste0(m_statenames[1:(5*U)],"_0")
  
  
  
  
  #m_statenames <- paste0(rep(unit_statenames,each=U),1:U)
  #ms_IVPnames <- paste0(m_statenames[1:(5*U)],"_0")
  
  
  m_U<-U
  
  m2_shared1 <- c('sigOBS','sigPRO','muEI','muIS','muIA','muACI','muCIS',"bT","bR","bB")
  m2_shared_names1<- paste0(rep(m2_shared1,each=m_U),1:m_U)
  m2_shared2<-c('K','F')
  m2_shared_names2<-paste0(m2_shared2,"_0")
  m2_shared_names2<-paste0(rep(m2_shared_names2,each=m_U),1:m_U)
  #m2_shared_names3<- c(m2_shared_names,m2_shared_names2)
  m2_shared3<-c('rho','q','c')
  m2_shared_names3<-paste0(rep(m2_shared3,each=m_U),1:m_U)
  m2_shared5<-c('ba','bb','bc','bd','be','bf')
  m2_shared_names5<-paste0(rep(m2_shared5,each=m_U),1:m_U)
  m2_shared_names<-c(m2_shared_names1,m2_shared_names2,m2_shared_names3, m2_shared_names5)
  
  m2_unit_ivp_names <- c('S','E','I','A','CI')
  m2_statenames <-  paste0(m2_unit_ivp_names,"_0")
  m2_ivp_names <- paste0(rep(m2_statenames,each=m_U),1:m_U)
  
  m_paramnames <- c(m2_shared_names,m2_ivp_names)
  m_paramnames1<- c(m2_shared_names1,m2_shared_names3)
  m2_shared_log <- c('sigOBS','sigPRO','muEI','muIS','muIA','muACI','muCIS')
  
  m2_shared_names_log<- paste0(rep(m2_shared_log,each=m_U),1:m_U)
  m2_shared_names_log<-c(m2_shared_names_log,m2_shared_names2)
  m2_shared_names_logit <- c(m2_shared_names3)
  
  pt<-parameter_trans(
    log=m2_shared_names_log,
    logit=c(m2_shared_names_logit,m2_ivp_names)
  )
  
  
  statpo<- spatPomp(cases,
                    units  = "villcode",
                    times = "time",
                    t0=2*cases$time[1]-cases$time[2],
                    unit_statenames = unit_statenames,
                    covar=covar,
                    rprocess=euler(Csnippet(ms_rprocess),delta.t=dt),
                    #skeleton=vectorfield(simul),
                    unit_accumvars = c('H','W','err'),
                    paramnames= m_paramnames,
                    partrans=pt,
                    globals=m_globals,
                    rinit=initlz,
                    dmeasure = dmeas,
                    rmeasure=rmeas,
                    dunit_measure= dunit_measure,
                    eunit_measure=eunit_measure,
                    vunit_measure = vunit_measure 
  )
  
  
  
  
  
}