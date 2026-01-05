devtools::load_all()

load("~/Downloads/std_full_joint_wQ_int.RData")

use_par = c("beh|Bm","beh|Bq","beh|s","beh|Q0",
            "VTA|M_diff", "THA|M_diff", 
            "AMG|Q_diff", "Ca1|Q_diff",
            "Ca23|Q_diff", "Pu|Q_diff",
            "Cau|Q_diff")

use_par = c("beh|Bq",
            "Amg|Q_diff", "Ca1|Q_diff",
            "Ca23|Q_diff", "Pu|Q_diff",
            "Cau|Q_diff")

nice_names <- c("$B['m']",
                "$s",
                "$VTA['M']",
                "$THA['M']")


nice_names <- c("$B['Q']",
                "$AMG['Q']",
                "$Ca1['Q']",
                "$Ca23['Q']",
                "$Pu['Q']",
                "Cau['Q']"
)

plot_relations(emc, plot_cred = T, only_cred = T, remove_non_cred = T,
               use_par = use_par,
               probs = c(.05, .95), nice_names = nice_names)
