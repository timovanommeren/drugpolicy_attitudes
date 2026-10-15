library(psych)
library(lavaan)
library(qgraph)

pilot <- read.csv(here::here("Data", "export", "pilots_joined.csv"))

cols <- c("beleid_cannabis", "beleid_psychedelica", "beleid_mdma", 
          "beleid_cocaine", "beleid_speed", "beleid_heroine")

beleid_illicit <- as.matrix(na.omit(pilot[cols]))

fa.parallel(beleid_illicit, cor = "cor", fa = "fa")
omega(beleid_illicit, poly = F)


model <- paste("pol =~", paste(cols, collapse = " + "))
fit <- cfa(model, pilot, estimator = "MLR", missing = "fiml")
summary(fit, fit.measures = TRUE, standardized = TRUE)

pilot$beleid_illegal <- NA
pilot$beleid_illegal[lavInspect(fit, "case.idx")] <- lavPredict(fit)[, 1]





network_legalizer <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                     pilot$beliefs_soci_1,
                                                     pilot$beliefs_crim_1,
                                                     pilot$beliefs_harm_3))))

network_legalizer <- as.matrix(network_legalizer)


pilot$beliefs_soci_1_scored
pilot$beliefs_soci_1

set.seed(2026)   
network <- mgm::mgm(network_legalizer, type = c(rep("g", 4)), level = c(rep(1, 4)),
                    regularize = TRUE, binarySign = T)


qgraph(network$pairwise$wadj * network$pairwise$signs,
       layout = "spring", labels = c("legalisation", "own choice", "prohib \n -> \n crim", "prohib \n -> \n harm"))








network_legalizer_2 <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                   pilot$beliefs_soci_1,
                                                   pilot$beliefs_crim_1,
                                                   pilot$beliefs_harm_3,
                                                   pilot$beliefs_heal_3))))

network_legalizer_2 <- as.matrix(network_legalizer_2)


set.seed(2026)   
network <- mgm::mgm(network_legalizer_2, type = c(rep("g", 5)), level = c(rep(1, 5)),
                    regularize = TRUE, binarySign = T)


qgraph(network$pairwise$wadj * network$pairwise$signs,
       layout = "spring", labels = c("legalisation", "own choice", "prohib \n -> \n crim", "prohib \n -> \n harm", "leg -> \n harm vulne "))






network_legalizer_3 <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                     pilot$beliefs_soci_1,
                                                     pilot$beliefs_crim_1,
                                                     pilot$beliefs_harm_3,
                                                     pilot$beliefs_heal_3,
                                                     pilot$emo_leg_blij,
                                                     pilot$emo_leg_bang_bezorgd))))

network_legalizer_3 <- as.matrix(network_legalizer_3)


set.seed(2026)   
network <- mgm::mgm(network_legalizer_3, type = c(rep("g", 5), "c", "c"), level = c(rep(1, 5), 2, 2),
                    regularize = TRUE, binarySign = T)


qgraph(network$pairwise$wadj * network$pairwise$signs,
       layout = "spring", labels = c("legalisation", "own choice", "prohib \n -> \n crim", "prohib \n -> \n harm", "leg -> \n harm vulne ", "blij", "bang"))







pilot$beliefs_crim_r <- 8 - pilot$beliefs_crim_3 

law_and_order <- c("beliefs_crim_r", "beliefs_crim_2")
pilot$law_and_order <- rowMeans(pilot[law_and_order], na.rm = TRUE)



network_prohibition <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                   pilot$beliefs_heal_1,
                                                    pilot$law_and_order,
                                                    pilot$beliefs_soci_3))))

network_prohibition <- as.matrix(network_prohibition)

set.seed(2026)   
estimated_prohibition <- mgm::mgm(network_prohibition, type = c(rep("g", 4)), level = c(rep(1, 4)),
                    regularize = TRUE, binarySign = T)

estimated_prohibition$pairwise$signs

qgraph(estimated_prohibition$pairwise$wadj * estimated_prohibition$pairwise$signs,
       layout = "spring", labels = c("legalisation", "deterrence", "L&O", "drugs bad"))





network_prohibition_HR <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                       pilot$beliefs_heal_1,
                                                       pilot$law_and_order,
                                                       pilot$beliefs_soci_3,
                                                       pilot$beliefs_heal_4))))

network_prohibition_HR <- as.matrix(network_prohibition_HR)

set.seed(2026)   
estimated_prohibition_HR <- mgm::mgm(network_prohibition_HR, type = c(rep("g", 5)), level = c(rep(1, 5)),
                                    regularize = TRUE, binarySign = T)

qgraph(estimated_prohibition_HR$pairwise$wadj * estimated_prohibition_HR$pairwise$signs,
       layout = "spring", labels = c("legalisation", "deterrence", "L&O", "drugs bad", "harm \n reduction"))




network_prohibition_HR <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                     pilot$beliefs_heal_1,
                                                     pilot$law_and_order,
                                                     pilot$beliefs_soci_3,
                                                     pilot$beliefs_heal_4,
                                                     pilot$beliefs_heal_2))))

network_prohibition_2 <- as.matrix(network_prohibition_2)

set.seed(2026)   
estimated_prohibition_2 <- mgm::mgm(network_prohibition_2, type = c(rep("g", 6)), level = c(rep(1, 6)),
                                  regularize = TRUE, binarySign = T)

estimated_prohibition_2$pairwise$signs

qgraph(estimated_prohibition_2$pairwise$wadj * estimated_prohibition_2$pairwise$signs,
       layout = "spring", labels = c("legalisation", "deterrence", "L&O", "drugs bad", "harm \n reduction", "health \n care"))






network_prohibition_3 <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                                       pilot$beliefs_heal_1,
                                                       pilot$law_and_order,
                                                       pilot$beliefs_soci_3,
                                                       pilot$beliefs_heal_4,
                                                       pilot$beliefs_heal_2,
                                                       pilot$emo_leg_bang_bezorgd,
                                                       pilot$emo_leg_boos))))

network_prohibition_3 <- as.matrix(network_prohibition_3)

set.seed(2026)   
estimated_prohibition_3 <- mgm::mgm(network_prohibition_3, type = c(rep("g", 6), "c", "c"), level = c(rep(1, 6), 2, 2),
                                    regularize = TRUE, binarySign = T)

estimated_prohibition_3$pairwise$signs

qgraph(estimated_prohibition_3$pairwise$wadj * estimated_prohibition_3$pairwise$signs,
       layout = "spring", labels = c("legalisation", "deterrence", "L&O", "drugs bad", "harm \n reduction", "health \n care", "bang", "boos"))





network_full <-  as.data.frame((na.omit(cbind(pilot$beleid_illegal,
                                               pilot$beliefs_heal_1,
                                               pilot$law_and_order,
                                               pilot$beliefs_soci_3,
                                               pilot$beliefs_heal_4,
                                               pilot$beliefs_heal_2,
                                               pilot$beliefs_soci_1,
                                               pilot$beliefs_crim_1,
                                               pilot$beliefs_harm_3,
                                               pilot$beliefs_heal_3))))


network_full <- as.matrix(network_full)

set.seed(2026)   
estimated <- mgm::mgm(network_full, type = c(rep("g", 10)), level = c(rep(1, 10)),
                                    regularize = TRUE, binarySign = T)

estimated$pairwise$signs

qgraph(estimated$pairwise$wadj * estimated$pairwise$signs,
       layout = "spring", labels = c("legalisation", "deterrence", "L&O", "drugs bad", "harm \n reduction", "health \n care", "own choice", "prohib \n -> \n crim", "prohib \n -> \n harm", "leg -> \n harm vulne "))
