fit_ibpf <- function(cases, covar, v_by_g, dt = 1/365, m_U = 10,
                     Nreps_global = 200, Nreps_eval = 10, Np_global = 1000,
                     Np_eval = 1000, Nbpf = 250, Np_ibpf = 5000,
                     mm_paramnames_shared, mm_paramnames_unit,
                     malaria_box, malaria_box1,
                     sp_reg = 0.5, cooling.fraction.50 = 0.5, Nplot=50,  paramnumberperunit=26,
                     cores = parallel::detectCores()) {
  # Load required libraries
  require(spatPomp); require(pomp); require(dplyr);
  require(tidyr); require(foreach); require(doParallel); require(doRNG);
  require(reshape2); require(ggplot2); require(rBeta2009)
  
  # Register parallel backend
  registerDoParallel(cores)

  
  # Subset data for units 1 and 2 if needed
  cases <- subset(cases, villcode %in% c(1:m_U))
  covar <- subset(covar, villcode %in% c(1:m_U))
  v_by_g <- v_by_g[1:m_U, 1:m_U]
  
  # Build the pomp object and parameter sets
  statpo <- malaria_model1(m_U, dt)
  parameters <- build_malaria_parameters(m_U, Nreps_global, paramnumberperunit,
                                         malaria_box, malaria_box1)
  param     <- parameters$param
  h_rw.sd1  <- parameters$h_rw.sd
  
  # Initial filters for sanity
  m_pf <- pfilter(statpo, Np = 20, params = param[1, ])
  message("Initial logLik pfilter: ", logLik(m_pf))
  
  # Run global ibpf across initial parameter rows
  Global_ibpf <- foreach(
    i = 1:Nreps_global,
    .packages = 'spatPomp', .combine = c, .errorhandling = 'remove'
  ) %dopar% {
    aa <- as.numeric(param[i, ])
    names(aa) <- colnames(param)
    coef(statpo) <- aa
    ibpf(statpo,
         Nbpf = Nbpf,
         Np = Np_ibpf,
         sharedParNames = mm_paramnames_shared,
         unitParNames   = mm_paramnames_unit,
         spat_reg       = sp_reg,
         rw.sd          = h_rw.sd1,
         cooling.fraction.50 = cooling.fraction.50,
         block_size     = 1)
  }
  
  # Extract parameter estimates
  ibpf_params <- t(sapply(Global_ibpf, coef))
  colnames(ibpf_params) <- colnames(param)
  # Average shared parameters across units
  for (sp in mm_paramnames_shared) {
    for (j in seq_len(m_U)) {
      ibpf_params[, paste0(sp, j)] <- rowMeans(
        ibpf_params[, paste0(sp, 1:m_U), drop = FALSE]
      )
    }
  }
  
  K1 <- nrow(ibpf_params)
  # Evaluate log-likelihoods via block pfilter
  likMat <- foreach(
    i = seq_len(m_U * K1), .combine = rbind,
    .packages = 'spatPomp', .errorhandling = 'stop'
  ) %dopar% {
    idx <- ((i - 1) %/% m_U) + 1
    coef(statpo) <- ibpf_params[idx, ]
    a<- apply(bpfilter(
      statpo, Np = 1000,
      block_size = 1
    )@block.cond.loglik, 1, sum)
  }
  
  pfilterLikes <- data.frame(
    "ll" = rep(0, m_U*K1),
    "which" = rep(1:K1, each = m_U)
  )
  
  
  pfilterLikes$ll <- rowSums(likMat)  # Faster
  
  ibpf_logLik <- pfilterLikes %>%
    dplyr::group_by(which) %>%
    dplyr::summarize(logLik = logmeanexp(ll),
                     se = logmeanexp(ll, se = TRUE)[2])
  
  search1_results <- list()
  search1_results$logLiks <- ibpf_logLik
  search1_results$params <- ibpf_params
  search1_results$traces <- lapply(Global_ibpf, function(x) x@traces[, c('loglik', names(h_rw.sd1@call)[-1])])
  
  
  lik12<-search1_results$logLiks
  a<-search1_results$traces
  a<-a%>% melt()

  
  un<-which(a[a$iteration==(Nbpf-1) & a$variable=="loglik",]$value>lik12$logLik[Nplot])
  b=a[a$L1 %in% un,]

  # Generate the ggplot
  b_plot <- b%>%
    ggplot(aes(x=iteration,y=value,group=L1,color=factor(L1)))+
    geom_line()+
    guides(color=FALSE)+
    facet_wrap(~variable,scales="free_y",ncol=2)
  
  # Final result dataframe
  lik12<-as.data.frame(lik12)
  result <- data.frame(logLik=as.numeric(lik12[,2]),logLik_se=as.numeric(lik12[,3]),
                       t(sapply(Global_ibpf,coef)))
  
  result=arrange(result,-logLik)
  
  return(list(plot = b_plot, result = result))
}
