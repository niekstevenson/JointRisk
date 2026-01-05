compute_N_diff <- function(df) {
  # Prepare output vector
  N_diff <- numeric(nrow(df))
  Practice <- rep(TRUE, nrow(df))
  # Extract columns for speed
  left  <- as.character(df$stimulus_symbol_left)
  right <- as.character(df$stimulus_symbol_right)
  chosen <- as.character(df$stim_chosen)
  is_practice <-  TRUE
  # Loop over trials
  for(i in seq_along(N_diff)) {
    if(i == 1) next
    # identify the OTHER stimulus on this trial
    other <- ifelse(chosen[i] == left[i], right[i], left[i])
    
    # count how many times each appeared up to trial i
    chosen_count <- sum(left[1:(i-1)]  == chosen[i] |
                          right[1:(i-1)] == chosen[i])
    other_count  <- sum(left[1:(i-1)]  == other    |
                          right[1:(i-1)] == other)
    
    # difference
    N_diff[i] <- chosen_count - other_count
    if(N_diff[i] != 0) is_practice <- FALSE
    if(!is_practice){
      Practice[i] <- FALSE
    }
  }
  df$N_diff <- N_diff
  df$practice <- Practice
  return(df)
}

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


# pars <- c("alpha", "t0", "Bm", "Bq", "s", "V0", "Q0", "Bm_d", "Bq_d", "alpha_d")

joint_ll <- function(pars, dadm, ...){
  pars_grids <- pars_symbols <- pars
  pars_grids['Bm'] <- pars_grids['Bm'] + 1/2*pars_grids['Bm_d']
  pars_grids['Bq'] <- pars_grids['Bq'] + 1/2*pars_grids['Bq_d']
  pars_grids['alpha'] <- pars_grids['alpha'] + 1/2*pars_grids['alpha_d']
  
  pars_symbols['Bm'] <- pars_symbols['Bm'] - 1/2*pars_symbols['Bm_d']
  pars_symbols['Bq'] <- pars_symbols['Bq'] - 1/2*pars_symbols['Bq_d']
  pars_symbols['alpha'] <- pars_symbols['alpha'] - 1/2*pars_symbols['alpha_d']
  pars_symbols <- pars_symbols[1:7]
  pars_grids <- pars_grids[1:7]
  data_grids <- dadm[dadm$task == "grids",] 
  data_symbols <- dadm[dadm$task == "symbols",]
  out <- ll(pars_grids, data_grids) + ll(pars_symbols, data_symbols)
  return(out)
}

ll <- function(pars, dadm, ...){
  pars[c("alpha", "Q0")] <- pnorm(pars[c("alpha", "Q0")]) # Makes sure t0 and alpha are between 0 and 1
  # makes sure all the other parameters are positive
  pars[c("s", "t0")] <- exp(pars[c("s", "t0")])
  if (any(dadm$rt < pars["t0"] ) || pars["t0"] < .05 || pars["alpha"] < 0.001 || pars["Q0"] < 0.001) {
    return(sum(log(rep(1e-10, nrow(dadm)))))
  }
  Qvals <- rep(pars["Q0"], times=12)
  Qvals[unlist(dadm[1,c('stim_left', 'stim_right')])] <- unlist(dadm[1,c('p_win_left', 'p_win_right')])
  dadm <- dadm[!dadm$practice,]
  n_trials <- nrow(dadm)
  v <- matrix(NA,nrow = n_trials, ncol = 2)
  for(i in 1:n_trials){
    v[i,1] <- exp(pars["V0"]) + pars["Bm"] * (dadm$val_left[i] - dadm$val_right[i])  +
      pars["Bq"]*(Qvals[dadm$stim_left[i]] - Qvals[dadm$stim_right[i]])
    v[i,2] <- exp(pars["V0"]) + pars["Bm"] * (dadm$val_right[i] - dadm$val_left[i])  +
      pars["Bq"]*(Qvals[dadm$stim_right[i]] - Qvals[dadm$stim_left[i]])
    Qvals[dadm$stim_chosen[i]] <- Qvals[dadm$stim_chosen[i]] + pars["alpha"] * (dadm$rewarded[i] - Qvals[dadm$stim_chosen[i]])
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

synchronize_timeseries_events <- function(timeseries, events) {
  # Function to synchronize timeseries and events data
  # Ensures both have the same runs per subject and filters timeseries based on onset times
  
  # Get unique subjects present in both datasets
  common_subjects <- intersect(unique(timeseries$subjects), unique(events$subjects))
  
  # Initialize output lists
  timeseries_out <- data.frame()
  events_out <- data.frame()
  
  # Loop over subjects
  for(sub in common_subjects) {
    # Get subject-specific data
    ts_sub <- timeseries[timeseries$subjects == sub, ]
    ev_sub <- events[events$subjects == sub, ]
    
    # Get runs present in both timeseries and events for this subject
    ts_runs <- unique(ts_sub$run)
    ev_runs <- unique(ev_sub$run)
    common_runs <- intersect(ts_runs, ev_runs)
    
    # Skip subject if no common runs
    if(length(common_runs) == 0) {
      warning(paste("Subject", sub, "has no common runs between timeseries and events"))
      next
    }
    
    # Filter to only keep common runs
    ts_sub_filtered <- ts_sub[ts_sub$run %in% common_runs, ]
    ev_sub_filtered <- ev_sub[ev_sub$run %in% common_runs, ]
    
    # Loop over runs within subject
    for(run in common_runs) {
      # Get run-specific data
      ts_run <- ts_sub_filtered[ts_sub_filtered$run == run, ]
      ev_run <- ev_sub_filtered[ev_sub_filtered$run == run, ]
      
      # Skip if no events in this run
      if(nrow(ev_run) == 0) {
        warning(paste("Subject", sub, "run", run, "has no events"))
        next
      }
      
      # Get min and max onset times for this run
      min_onset <- min(ev_run$onset, na.rm = TRUE)
      max_onset <- max(ev_run$onset, na.rm = TRUE)
      
      # Filter timeseries to be within 10 units of onset range
      ts_run_filtered <- ts_run[ts_run$time >= (min_onset - 15) & 
                                  ts_run$time <= (max_onset + 15), ]
      
      # Add filtered data to output
      timeseries_out <- rbind(timeseries_out, ts_run_filtered)
      events_out <- rbind(events_out, ev_run)
    }
  }
  
  # Return list with synchronized data
  return(list(timeseries = timeseries_out, events = events_out))
}

