rm(list = ls())
library(EMC2)
setwd("~/Documents/2025/RL-Risk/Analysis/Main")
source("utes.R")

# TO DO FILTER TIMESERIES PRACTICE BLOCK

# Neural preprocessing -----------------------------------------------
load("data/events_symbols.RData")
load("data/events_grids.RData")

events_grids$task <- "grids"
events_symbols$task <- "symbols"
events_grids$practice <- FALSE

for(sub in unique(events_grids$subjects)){
  events_grids[events_grids$subjects == sub,] <- compute_N_diff(events_grids[events_grids$subjects == sub,])
}

events_symbols$practice <- FALSE
for(sub in unique(events_symbols$subjects)){
  events_symbols[events_symbols$subjects == sub,] <- compute_N_diff(events_symbols[events_symbols$subjects == sub,])
}

# Some NA values in stim_chosen so recalculating those
all_events <- rbind(events_grids, events_symbols)
all_events$M_diff <- all_events$val_right - all_events$val_left
left_idx <- all_events$stim_chosen == all_events$stimulus_symbol_left
all_events$M_diff[left_idx] <- all_events$val_left[left_idx] - all_events$val_right[left_idx]

# Standardize
out <- data.frame()
for(sub in unique(all_events$subjects)){
  tmp <- all_events[all_events$subjects == sub,]
  for(task in unique(tmp$task)){
    tmp_task <- tmp[tmp$task == task,]
    for(run in unique(tmp_task$run)){
      tmp_run <- tmp_task[tmp_task$run == run,]
      tmp_run$N_diff <- (tmp_run$N_diff)/100
      tmp_run$M_diff <- (tmp_run$M_diff)/100
      out <- rbind(out, tmp_run)
    }
  }
}
all_events <-out; rm(out)

# filter subjects
load("data/timeseries_grids.RData")
load("data/timeseries_symbols.RData")


good_subs <- Reduce(intersect, list(timeseries_grids$subjects, timeseries_symbols$subjects,
                       events_grids$subjects, events_symbols$subjects))


all_events <- all_events[all_events$subjects %in% good_subs,]


# Little bit of preprocessing for timeseries
timeseries_grids <- timeseries_grids[timeseries_grids$subjects %in% good_subs,]
timeseries_symbols <- timeseries_symbols[timeseries_symbols$subjects %in% good_subs,]

timeseries_grids$time <- 1.38 * timeseries_grids$volume
timeseries_symbols$time <- 1.38 * timeseries_symbols$volume

timeseries_grids$volume <- NULL
timeseries_symbols$volume <- NULL
# This makes sure they can be safely concatenated
timeseries_grids$run <- timeseries_grids$run + 3


timeseries <- rbind(timeseries_grids, timeseries_symbols)
colnames(timeseries)[1:11] <- substr(colnames(timeseries)[1:11], 1,
                                           nchar(colnames(timeseries)[1:11]) - 3)


# Recode events to have the same run indexing as timeseries
all_events$run <- all_events$block_nr + 1 # block_nr is actually run here.


# Just a basic analysis to show differences between tasks
library(lme4)
m_full <- lmer(rt ~ task*(M_diff + N_diff) + (1|subjects), all_events)
m_null <- lmer(rt ~ M_diff + N_diff + (1|subjects), all_events)

# Model with task differences is preferred
anova(m_full, m_null)

# Need to first save off behavior
behavior <- all_events[,c("subjects", "rt", "p_win_left", "p_win_right", "val_left", "val_right", 
                          "stim_chosen", "stimulus_symbol_left", "stimulus_symbol_right", 
                          "choice_outcome", "task", 'practice', "choice_direction")]


all_events$trial <- 1
all_events <- all_events[!all_events$practice,]
all_events$run[all_events$task == "grids"] <- all_events$run[all_events$task == "grids"] + 3


updated <- synchronize_timeseries_events(timeseries, all_events)
events <- updated$events
timeseries <- updated$timeseries
# Reshape events for fitting with EMC2 function
events <- reshape_events(events,
                               c("trial", "N_diff", "M_diff", "rt", "task"),
                               duration = list(rt = function(x) x$rt),
                               modulation = list(rt = 1))
# STC
events$onset <- events$onset - 1.38/2

# Behavior preprocessing --------------------------------------------------
colnames(behavior)[8:9] <- c('stim_left', 'stim_right')

behavior$rewarded <- as.numeric(behavior$choice_outcome > 0)
behavior <- na.omit(behavior)
behavior$val_left <- behavior$val_left/100
behavior$val_right <- behavior$val_right/100

task1 <- behavior[behavior$task == "symbols", ]
task2 <- behavior[behavior$task == "grids", ]

task1$stim_left <- as.numeric(as.factor(task1$stim_left))
task1$stim_right <- as.numeric(as.factor(task1$stim_right))
task1$stim_chosen <- as.numeric(as.factor(task1$stim_chosen))

task2$stim_left <- as.numeric(as.factor(task2$stim_left))
task2$stim_right <- as.numeric(as.factor(task2$stim_right))
task2$stim_chosen <- as.numeric(as.factor(task2$stim_chosen))

data <- rbind(task1, task2)
# Based on Fabio analysis, block number 0 is excluded. 
# data <- data[data$blockNr != 0,]
data$subjects <- factor(data$subjects)
data$response <- NA
data$response[data$choice_direction == "response_left"] <- 1
data$response[data$choice_direction == "response_right"] <- 2

data <- data[,c('subjects', 'task', 'val_left','val_right','rt','stim_left', 'stim_right', 
                'p_win_left', 'p_win_right', 'stim_chosen', 'practice', 'rewarded',
                'response')]
data$subjects <- factor(data$subjects)

pars <- c("alpha", "t0", "Bm", "Bq", "s", "V0", "Q0", "Bm_d", "Bq_d", "alpha_d")

events$modulation[events$event_type == "task_symbols"] <- .5
events$modulation[events$event_type == "task_grids"] <- -.5
events$event_type[events$event_type %in% c('task_symbols', 'task_grids')] <- 'task_diff'

# Behavioral design, done!
design_risk <- design(model = joint_ll, custom_p_vector = pars)

# debug(convolve_design_matrix)
dm <- convolve_design_matrix(timeseries, events,
                            covariates = c("N_diff", "M_diff", "task_diff"),
                            factors = list("trial" = "trial", 
                                           "rt" = "rt"),
                            hrf_model = "glover", high_pass = TRUE,
                            high_pass_model = "cosine", scale = TRUE)



# Filter the timeseries
timeseries <- high_pass_filter(timeseries)

timeseries <- split_timeseries(timeseries)

# Build the fMRI design object with AR(1) noise
design_mri <- design_fmri(dm, model = MRI_AR1)
# Visualize the design matrix
plot_design_fmri(design_mri)

joint_design <- c(list(design_risk), rep(list(design_mri), length(timeseries)))
names(joint_design) <- c("beh", names(timeseries))

joint_data <- c(list('beh' = data), timeseries)


par_names <- names(sampled_pars(joint_design))
M_pars <- c(par_names[grepl("|Bm", par_names, fixed = T)], par_names[grepl("|M_diff", par_names, fixed = T)])
N_pars <- c(par_names[grepl("beh|s", par_names, fixed = T)], par_names[grepl("beh|Q0", par_names, fixed = T)],
            par_names[grepl("|N_diff", par_names, fixed = T)])

sem_settings <- define_sem_structure(task_grids, joint_design, c("M_sens", "N_sens"),
                                     lambda_specs = list(M_sens = M_pars, N_sens = N_pars))
sem_settings$factor_groups <- c(1,1)
sem_settings$covariates <- data.frame(cov = rep(0, 24))
sem_settings$K_mat <- matrix(rep(0, length(par_names)))
sem_settings$G_mat <- matrix(rep(0, 2))
sem_settings$B_mat <- matrix(rep(0, 4), nrow = 2, ncol = 2)
samplers <- make_emc(joint_data, joint_design, type = "standard")

debug(joint_ll)
test <- init_chains(samplers, particles = 3, cores_for_chains = 1)
# 
# devtools::load_all("~/Documents/2025/EMC2/")
# debug(run_stage)
# fit(test, cores_for_chains = 1)

samplers <- fit(samplers, cores_per_chain = 24, cores_for_chains = 3, fileName = "joint_noQ.RData")

# res <- compare(samplers, BayesFactor = F)
# save(res, file = "new_samples/res_fRD.RData")
