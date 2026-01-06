rm(list = ls())
library(EMC2)
load("Analysis/Main/samples/final_model_tight_prior_2pargroups.RData")

nice_names <- names(sampled_pars(emc))
x <- nice_names[-c(1:10)] 
x <- sub(
  "^([^|]+)\\|([MNQ])_diff$",
  "$\\1[Delta]^'\\2'",
  x
)
nice_names[11:length(nice_names)] <- x
nice_names[1:10] <- substring(nice_names[1:10], 5)

emc <- subset(emc, filter =500)

names(nice_names) <- names(sampled_pars(emc))


for(behav in c("beh|Bm", "beh|Bq", "beh|Q0", "beh|s")){
  all <- credint(emc, selection = "correlation", use_par = behav)[[1]]
  cred_idx <- all[, 1] > 0 | all[, 3] < 0
  select <- all[cred_idx,]
  name_idx <- which(names(sampled_pars) == behav)
  if(sum(cred_idx) == 0) next
  pdf(file = paste0("Paper/figs/", behav, ".pdf"), height = .75*sum(cred_idx)+3, width = .75*sum(cred_idx) +3.5)
  plot_relations(emc, use_par = c(behav, rownames(select)), nice_names = nice_names[c(behav, rownames(select))])
  dev.off()
}
