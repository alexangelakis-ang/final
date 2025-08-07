build_malaria_parameters <- function(m_U, K, paramnumberperunit, malaria_box, malaria_box1) {
  K1 <- m_U * paramnumberperunit
  param <- data.frame(matrix(0, K, K1))
  
  for (i in 1:K) {
    # Parameter names
    m2_shared <- c('sigOBS','sigPRO','muEI','muIS','muIA','muACI','muCIS','bT','bR','bB')
    m2_shared_names<- paste0(rep(m2_shared,each=m_U),1:m_U)
    
    m2_shared2<-c('K','F')
    m2_shared_names2<-paste0(m2_shared2,"_0")
    m2_shared_names2<-paste0(rep(m2_shared_names2,each=m_U),1:m_U)
    
    m2_shared4<-c('rho','q','c')
    m2_shared_names4<-paste0(rep(m2_shared4,each=m_U),1:m_U)
    
    m2_shared5 <- c('ba','bb','bc','bd','be','bf')
    m2_shared_names5 <- paste0(rep(m2_shared5, each = m_U), 1:m_U)
    
    m2_shared_names_all <- c(m2_shared_names, m2_shared_names4, m2_shared_names2, m2_shared_names5)
    
    # Draw shared parameters
    m2_shared_params <- rep(apply(malaria_box[1:15, ], 1, function(x) runif(1, x[1], x[2])), each = m_U)
    m2_shared_params1 <- rep(apply(malaria_box1[1:6, ], 1, function(x) runif(1, x[1], x[2])), each = m_U)
    m2_shared_params <- c(m2_shared_params, m2_shared_params1)
    names(m2_shared_params) <- m2_shared_names_all
    
    # IVPs
    m2_unit_ivp_names <- c('S','E','I','A','CI')
    m2_statenames <- paste0(m2_unit_ivp_names, "_0")
    m2_ivp_names <- paste0(rep(m2_statenames, each = m_U), 1:m_U)
    
    paramss <- rdirichlet(1, rep(1, 5))  # Dirichlet distribution
    m2_ivps <- rep(paramss[1:5], each = m_U)
    names(m2_ivps) <- m2_ivp_names
    
    m2_params <- c(m2_shared_params, m2_ivps)
    param[i, ] <- m2_params
    colnames(param) <- c(m2_shared_names_all, m2_ivp_names)
  }
  
  
  # Random walk SD setup
  coef_names <- names(param)
  
  rw_sd_list <- setNames(rep(list(0.02), length(coef_names)), coef_names)
  
  h_rw.sd <- do.call(rw_sd, rw_sd_list)
  
  # Return both param and h_rw.sd as a list
  return(list(param = param, h_rw.sd = h_rw.sd))
}


