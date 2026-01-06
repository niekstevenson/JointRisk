rm(list = ls())
library(EMC2)
load("Analysis/Main/samples/final_model_tight_prior_2pargroups.RData")
credint(emc)

# Filter
sub_emc <- subset(emc, length.out = 1000)


# Get credible results
res <- credint(sub_emc)[[1]]

cred_idx <- res[, 1] > 0 | res[, 3] < 0

non_nuisance <- !grepl("constant", rownames(res)) & !grepl("rt", rownames(res)) &
  !grepl("sd", rownames(res)) & !grepl("trial", rownames(res))

res[cred_idx & non_nuisance, ]


# Plot neural effects
library(ggplot2)
library(patchwork)

get_dat <- function(res, suffix) {
    rows <- grep(paste0("\\|", suffix), rownames(res))
    if (length(rows) == 0) {
        return(NULL)
    }
    dat <- as.data.frame(res[rows, , drop = FALSE])
    colnames(dat) <- c("lower", "Percent Signal Change", "upper")
    dat$region <- gsub(paste0("\\|", suffix), "", rownames(dat))
    return(dat)
}

plot_bar <- function(dat, title, ylims) {
    if (is.null(dat)) {
        return(NULL)
    }
    ggplot(dat, aes(x = region, y = `Percent Signal Change`)) +
        geom_bar(stat = "identity", fill = "grey") +
        geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
        theme_classic() +
        theme(plot.title = element_text(hjust = 0.5)) +
        geom_hline(yintercept = 0, linetype = "dashed") +
        coord_cartesian(ylim = ylims) +
        ggtitle(title)
}

d1 <- get_dat(res, "Q_diff")
d2 <- get_dat(res, "M_diff")
d3 <- get_dat(res, "N_diff")

all_vals <- c(d1$lower, d1$upper, d2$lower, d2$upper, d3$lower, d3$upper)
ylims <- range(all_vals, na.rm = TRUE)

p1 <- plot_bar(d1, expression(Delta[Q]), ylims)
p2 <- plot_bar(d2, expression(Delta[M]), ylims)
p3 <- plot_bar(d3, expression(Delta[N]), ylims)

p1 + p2 + p3 + plot_layout(nrow = 1)

pdf(file = "Paper/figs/neural_main_effects.pdf", width = 4, height =10)
p1 + p2 + p3 + plot_layout(nrow = 3)
dev.off()


# Get Bayes Factors
interest <- rownames(res)[non_nuisance]

for(i in interest){
  print(i)
  print(hypothesis(sub_emc, parameter = i, do_plot = FALSE))
}




