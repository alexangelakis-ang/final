getwd()       # See current working directory
setwd("D:\\metapopulation\\github\\final")

load("synthetic_cases.rda") #load cases dataframe
load("synthetic_covar.rda") #load covariates dataframe
load("distance.rda") #load weights calculated by distance of the units



Sys.setenv(LANG = "en")
Sys.setlocale("LC_ALL", "English")




malaria_box <- rbind(
  sigOBS=c(0.2,0.35), sigPRO=c(0.3,0.5),
  muEI=c(2.5,6),muIS=c(0,6.5),muIA=c(5,25),muACI=c(0,2.5),muCIS=c(5,25),
  bT=c(-1,1),bR=c(-1,1),bB=c(-1,1), rho=c(0,0.6),
  q=c(0.5,0.85),c=c(0.2,0.5),
  K_0=c(0,5),F_0=c(0,0.5)
)

malaria_box1 <- rbind(
  ba=c(3.25,3.75),bb=c(-1,0.5),bc=c(3.25,4),bd=c(0.5,1.5),be=c(0,1.5),bf=c(1.5,2.5)
)

mm_paramnames1 <- c("sigOBS","sigPRO","muEI","muIS","muIA","muACI","muCIS","q","c","ba","bb","bc","bd","be","bf")
mm_paramnames2 <- c("rho","bT","bR","bB","K_0","F_0","S_0","E_0","I_0","A_0","CI_0")

source("malaria_model1.R")
source("build_malaria_parameters.R")
source("fit_ibpf.R")
library(doRNG)
registerDoRNG(3937398)
paramnumberperunit<-26


res <- fit_ibpf(
  cases     = cases,
  covar     = covar,
  v_by_g    = v_by_g,
  dt        = 1/365,
  m_U       = 10,            # or however many units you subset
  mm_paramnames_shared = mm_paramnames1,
  mm_paramnames_unit = mm_paramnames2,
  malaria_box   = malaria_box,
  malaria_box1  = malaria_box1,
  Nreps_global=100,
  paramnumberperunit=26,
  cores     = 52            # match your parallel setup
)


result<- res$result
params <- result[1,3:262]
cases=arrange(cases,time)
simT<-NULL
for(j in 1:1000){
  sim <- simulate(statpo,params=params)
  aa1<- sim@data
  tot_mal <- c(aa1)
  simT <- cbind(simT,tot_mal )
}

cases$mean <-  apply(simT, 1, function(x){mean(x, na.rm = T)})
cases$var <- apply(simT, 1, function(x){var(x, na.rm = T)})
cases$median <- apply(simT, 1, function(x){median(x, na.rm = T)})
cases$qtLow <- apply(simT, 1, function(x){quantile(x,probs = 0.1, na.rm = T)})
cases$qtHigh<-apply(simT,1, function(x){quantile(x,probs = 0.9, na.rm = T)})




library(dplyr)
library(ggplot2)
library(purrr)
library(cowplot)

villages_use <- head(villages, 10)

plot_village <- function(df, vill) {
  df %>%
    filter(villcode == vill) %>%
    ggplot(aes(x = time)) +
    geom_ribbon(aes(ymin = qtLow, ymax = qtHigh), alpha = 0.2, fill = "blue") +
    geom_line(aes(y = mean), size = 0.8, color = "blue") +
    geom_line(aes(y = tot_mal), size = 0.8, color = "red") +
    scale_x_continuous(breaks = 2008:2020) +
    labs(x = NULL, y = NULL) +
    theme_classic()
}

plots1 <- map(villages_use, ~ plot_village(cases, .x))

# Roman-numeral labels like "I: Cluster 1", ..., "X: Cluster 10"
labels <- paste0(as.roman(seq_along(villages_use)), ": Cluster ", seq_along(villages_use))

panel <- plot_grid(
  plotlist = plots1, ncol = 2,
  labels = labels, label_size = 14, label_fontface = "bold",
  hjust = 0, vjust = 1, label_x = 0.02, label_y = 0.98
)

panel <- ggdraw(panel) +
  draw_label("Year", x = 0.5, y = 0.02, vjust = 1, size = 24) +
  draw_label("Malaria Cases", x = 0.02, y = 0.5, angle = 90, vjust = 0, size = 24)

panel


cases_sum <- cases %>%
  group_by(time) %>%
  summarise(
    tot_mal_total = sum(tot_mal, na.rm = TRUE),
    qtLow  = sum(qtLow,  na.rm = TRUE),  # see note below about CI
    qtHigh = sum(qtHigh, na.rm = TRUE),
    median = sum(median, na.rm = TRUE),
    mean   = sum(mean,   na.rm = TRUE),
    .groups = "drop"
  )

aplot_sum <- ggplot(cases_sum, aes(x = time)) +
  geom_ribbon(aes(ymin = qtLow, ymax = qtHigh), alpha = 0.2, fill = "blue") +
  geom_line(aes(y = mean), size = 0.8, color = "blue") +
  geom_line(aes(y = tot_mal_total), size = 0.8, color = "red") +
  scale_x_continuous(breaks = 2008:2020) +
  labs(x = "Year", y = "Malaria Cases") +
  theme_classic(base_size = 20)

aplot_sum

