rm(list = ls())
library(EMC2)
load("Main/final_model.RData")

# Filter
sub_emc <- subset(emc, length.out = 1000)

nice_names <- names(sampled_pars(sub_emc))
nice_names <- substr(nice_names, 1, 8)


for(behav in c("beh|Bm", "beh|Bq", "beh|Q0", "beh|s")){
  all <- credint(emc, selection = "correlation", use_par = behav)[[1]]
  cred_idx <- all[, 1] > 0 | all[, 3] < 0
  select <- all[cred_idx,]
  plot_relations(emc, use_par = c(behav, rownames(select)))
}

plot_relations(sub_emc, use_par = c("beh|Bm", "beh|Bm"))


pdf(file = "full_cors.pdf", width = 27, height = 27)
plot_relations(emc, nice_names = nice_names)
dev.off()
