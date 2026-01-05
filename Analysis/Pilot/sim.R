rm(list=ls())

# devtools::install("EMC2-main/")
library(EMC2)
load("/home/niek/Downloads/data_risk.RData")
load("/home/niek/Downloads/task1_V0_Bqm_nARDQ0_noblock0 (1).RData")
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
data$subjects <- factor(data$subjects)
levels(data$subjects) <- 1:length(levels(data$subjects))

make_dadm <- function(df){
  df_expanded <- df[rep(1:nrow(df), each = 2), ]
  df_expanded$lR <- rep(c(1, 2), times = nrow(df))
  df_expanded$lR <- factor(df_expanded$lR)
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



new_sim <- function(pars, dadm){
  pars[c("alpha", "Q0")] <- pnorm(pars[c("alpha", "Q0")]) # Makes sure t0 and alpha are between 0 and 1
  # makes sure all the other parameters are positive
  pars[c("s", "t0")] <- exp(pars[c("s", "t0")])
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

  out <- EMC2:::rRDM(dadm$lR, pars)
  return(out)
}


plot_relations(emc)
data <- data[data$blockNr != 0,]
# Only the first task for now
data <- data[data$task == "symbols",]

N <- 50
out <- vector("list", length = length(emc[[1]]$data))
pars <- parameters(emc, N = N, selection = "alpha", remove_dup = FALSE, remove_constants = FALSE)
excl_subs <- as.numeric(unique(pars$subjects[rowSums(is.na(pars)) > 0]))

for(i in 1:length(out)){
  if(i %in% excl_subs) next
  df <- data.frame()
  print(i)
  tmp <- data[data$subjects == i,] # Change to symbols for session 1
  tmp_pars <- pars[pars$subjects == i,]
  for(k in 1:N){
    simd <- new_sim(unlist(tmp_pars[k,-1]), tmp)
    simd$rep <- k
    simd <- cbind(simd, tmp[,c("subjects", "blockNr", "val_left", "val_right",
                               "prob_left", "prob_right", "stim_left", "stim_right", "task",
                               "EV_right", "EV_left")])
    df <- rbind(df, simd)
  }
  out[[i]] <- df
}

df <- do.call(rbind, out)
df$simulated <- T


data$rep <- -999
data <- data[,c("rt", "response", "rep", "subjects","blockNr", "val_left", "val_right",
                "prob_left", "prob_right", "stim_left", "stim_right", "task",
                "EV_right", "EV_left")]
data$simulated <- F
colnames(data)[1:2] <- c("rt", "R")
data <- data[,c("R", "rt", colnames(data)[3:ncol(data)])]
data$R <- factor(as.numeric(data$R))
both <- rbind(df, data)

both <- both[!is.infinite(both$rt),]


both$val_chosen <- as.factor(ifelse(both$R == 1, both$val_left, both$val_right))
both$prob_chosen <- ifelse(both$R == 1, both$prob_left, both$prob_right)
both <- both[!is.infinite(both$rt),]
library(dplyr)
agg <- both %>% select(rt, val_chosen, simulated, rep) %>%
  group_by(val_chosen, simulated, rep) %>%
  summarise(mean_rt = mean(rt, na.rm = T)) %>%
  group_by(val_chosen, simulated) %>%
  summarise(upper = quantile(mean_rt, 0.975),
            lower = quantile(mean_rt, 0.025),
            rt = median(mean_rt))

agg$val_chosen <- as.numeric(as.character(agg$val_chosen))
agg$val_chosen <- agg$val_chosen*100

agg$simulated <- factor(agg$simulated)
levels(agg$simulated) <- c("Data", "Predictives")
library(ggplot2)
p1 <- ggplot(agg, aes(x = val_chosen, y = rt, group = simulated, color = simulated)) +
  geom_line(size = 1.2) +
  geom_point(size = 3.5) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper, fill = simulated),
    alpha = 0.1,
    size = .2
  ) +
  scale_color_manual(values = c("Data" = "purple", "Predictives" = "darkgreen")) +
  scale_fill_manual(values = c("Data" = "purple", "Predictives" = "darkgreen")) +
  labs(
    x = "Magnitude Chosen",
    y = "Reaction Time (rt)",
    color = "Source",
    fill = "Source"
  ) +
  coord_cartesian(ylim = c(.85, 1.05), xlim = c(20, 100)) +
  theme_minimal(base_size = 20) +
  theme(
    panel.border = element_blank(), # Remove borders
    axis.line = element_line(color = "black") # Keep only axis lines
  )

p1

agg <- both %>% select(rt, prob_chosen, simulated, rep) %>%
  group_by(prob_chosen, simulated, rep) %>%
  summarise(mean_rt = mean(rt, na.rm = T)) %>%
  group_by(prob_chosen, simulated) %>%
  summarise(upper = quantile(mean_rt, 0.975),
            lower = quantile(mean_rt, 0.025),
            rt = median(mean_rt))

agg$simulated <- factor(agg$simulated)

levels(agg$simulated) <- c("Data", "Predictives")

p2 <- ggplot(agg, aes(x = prob_chosen, y = rt, group = simulated, color = simulated)) +
  geom_line(size = 1.2) +
  geom_point(size = 3.5) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper, fill = simulated),
    alpha = 0.1,
    size = .2
  ) +
  scale_color_manual(values = c("Data" = "purple", "Predictives" = "darkgreen")) +
  scale_fill_manual(values = c("Data" = "purple", "Predictives" = "darkgreen")) +
  labs(
    x = "Probability Chosen",
    y = "Reaction Time (rt)",
    color = "Source",
    fill = "Source"
  ) +
  coord_cartesian(xlim = c(22, 88), ylim = c(.85, 1.05)) +
  theme_minimal(base_size = 20) +
  theme(
    panel.border = element_blank(), # Remove borders
    axis.line = element_line(color = "black") # Keep only axis lines
  )

library(ggpubr)

ggarrange(p1, p2, common.legend = T)

