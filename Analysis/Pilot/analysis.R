rm(list=ls())
make_dadm <- function(df){
  df_expanded <- df[rep(1:nrow(df), each = 2), ]
  df_expanded$lR <- rep(c(1, 2), times = nrow(df))
  df_expanded$winner <- df_expanded$lR == df_expanded$response
  # Reorder rows so replicate rows are directly below originals
  row.names(df_expanded) <- NULL
  return(df_expanded)
}

change_pars <- function(pars, lM){
  # Duplicate the rows of pars
  pars_expanded <- pars[rep(1:nrow(pars), each = 2), ]

  # Interleave vectors
  v <- c(rbind(pars$v1, pars$v2))
  # Create the final data frame
  pars_out <- data.frame(
    A = pars_expanded$A,
    B = pars_expanded$B,
    t0 = pars_expanded$t0,
    s = pars_expanded$s,
    v = v
  )
  return(pars_out)
}


log_likelihood_race_custom <- function(pars,dadm,min_ll=log(1e-10))
  # Race model summed log likelihood
{
  # pars <- change_pars(pars, dadm$response)
  lds <- numeric(dim(dadm)[1]) # log pdf (winner) or survivor (losers)
  lds[dadm$winner] <- log(EMC2:::dRDM(rt=dadm$rt[dadm$winner],
                                      pars=pars[dadm$winner,]))
  n_acc <- length(unique(dadm$response))
  if (n_acc>1) lds[!dadm$winner] <- log(1-EMC2:::pRDM(rt=dadm$rt[!dadm$winner],pars=pars[!dadm$winner,]))
  if (n_acc>1) {
    winner <- dadm$winner
    ll <- lds[winner]
    if (n_acc==2) {
      ll <- ll + lds[!winner]
    } else {
      ll <- ll + apply(matrix(lds[!winner],nrow=n_acc-1),2,sum)
    }
    ll[is.na(ll)] <- min_ll
  }
  return(sum(pmax(min_ll,ll)))
}


# devtools::install("EMC2-main/")
library(EMC2)
# source("wald.R")
load("data_risk.RData")


data <- na.omit(data)
data$val_left <- data$val_left/100
data$val_right <- data$val_right/100
data$rt <- data$rt/1000

data$rewarded[data$rewarded > 0] <- 1

data$response[data$response == "left"] <- 1
data$response[data$response == "right"] <- 2
colnames(data)[2] <- "subjects"

task1 <- data[data$task == "symbols", ]
task2 <- data[data$task == "grids", ]

subs_to_keep <- intersect(task1$subjects, task2$subjects)
t1 <- aggregate(correct ~ subjects, task1, FUN = mean)
subs_to_keep <- intersect(subs_to_keep, t1$subjects[t1$correct > .55])

t2 <- aggregate(correct ~ subjects, task2, FUN = mean)
subs_to_keep <- intersect(subs_to_keep, t2$subjects[t2$correct > .55])

task1 <- task1[task1$subjects %in% subs_to_keep,]
task2 <- task2[task2$subjects %in% subs_to_keep,]

task1$stim_left <- as.numeric(as.factor(task1$stim_left))
task1$stim_right <- as.numeric(as.factor(task1$stim_right))
task1$stim_chosen <- as.numeric(as.factor(task1$stim_chosen))

task2$stim_left <- as.numeric(as.factor(task2$stim_left))
task2$stim_right <- as.numeric(as.factor(task2$stim_right))
task2$stim_chosen <- as.numeric(as.factor(task2$stim_chosen))

data <- rbind(task1, task2)
# Based on Fabio analysis, block number 0 is excluded.
data <- data[data$blockNr != 0,]
data$subjects <- factor(data$subjects)
levels(data$subjects) <- 1:length(levels(data$subjects))
data <- data[,c('subjects', 'task', 'blockNr', 'val_left','val_right','rt','rewarded','stim_left', 'stim_right', 'response',  'stim_chosen')]
data$subjects <- factor(data$subjects)
task1 <- data[data$task == "symbols",]

task1 <- data[data$task == "symbols",]
task2 <- data[data$task == "grids",]

# Left == 1, Right == response 2

ll <- function(pars, dadm, ...){
  pars[c("alpha", "Q0")] <- pnorm(pars[c("alpha", "Q0")]) # Makes sure t0 and alpha are between 0 and 1
  # makes sure all the other parameters are positive
  pars[c("s", "t0")] <- exp(pars[c("s", "t0")])
  if (any(dadm$rt < pars["t0"] ) || pars["t0"] < .05 || pars["alpha"] < 0.001 || pars["Q0"] < 0.001) {
    return(sum(log(rep(1e-10, nrow(dadm)))))
  }
  n_trials <- nrow(dadm)
  v <- matrix(NA,nrow = n_trials, ncol = 2)
  Qvals <- rep(pars["Q0"], times=12)
  for(i in 1:n_trials){
    v[i,1] <- exp(pars["V0"]) + pars["Bm"] * dadm$val_left[i]  + pars["Bq"]*Qvals[dadm$stim_left[i]] + exp(pars["Bqm"])*(Qvals[dadm$stim_left[i]]* dadm$val_left[i])
    v[i,2] <- exp(pars["V0"]) + pars["Bm"] * dadm$val_right[i]  + pars["Bq"]*Qvals[dadm$stim_right[i]] + exp(pars["Bqm"])*(Qvals[dadm$stim_right[i]]* dadm$val_right[i])
    Qvals[dadm$stim_chosen[i]] <- Qvals[dadm$stim_chosen[i]] + pars["alpha"] * (dadm$rewarded[i] - Qvals[dadm$stim_chosen[i]])
    # v[i,1] <- exp(pars["V0"]) + pars["Bm"] * (dadm$val_left[i] - dadm$val_right[i])  +
    #   pars["Bq"]*(Qvals[dadm$stim_left[i]] - Qvals[dadm$stim_right[i]]) +
    #   exp(pars["Bqm"])*(Qvals[dadm$stim_left[i]]* dadm$val_left[i] - Qvals[dadm$stim_right[i]]* dadm$val_right[i])
    # v[i,2] <- exp(pars["V0"]) + pars["Bm"] * (dadm$val_right[i] - dadm$val_left[i])  +
    #   pars["Bq"]*(Qvals[dadm$stim_right[i]] - Qvals[dadm$stim_left[i]]) +
    #   exp(pars["Bqm"])*(Qvals[dadm$stim_right[i]]* dadm$val_right[i] - Qvals[dadm$stim_left[i]]* dadm$val_left[i])
    # Qvals[dadm$stim_chosen[i]] <- Qvals[dadm$stim_chosen[i]] + pars["alpha"] * (dadm$rewarded[i] - Qvals[dadm$stim_chosen[i]])
  }
  dadm <- make_dadm(dadm)

  pars <- change_pars(data.frame(A = rep(0, n_trials), B = rep(1, n_trials),
                                 t0 = rep(pars["t0"], n_trials),
                                 s = rep(pars["s"], n_trials),
                                 v1 = v[, 1], v2 = v[, 2]),
                      lM = dadm$lM)

  out <- log_likelihood_race_custom(pars, dadm)
  return(out)
}

pars <- c("alpha", "t0", "Bm", "Bq", "Bqm", "s", "V0", "Q0")

design_risk <- design(model = ll, custom_p_vector = pars)

# debug(ll)
# debug(log_likelihood_race_custom)
samplers <- make_emc(task1, design_risk)
samplers <- fit(samplers, cores_per_chain = 3, cores_for_chains = 10, fileName = "task1_V0_Bqm_nARDQ0_noblock0.RData")
