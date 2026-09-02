# =============================================================================
# linear_models.R
# -----------------------------------------------------------------------------
# Exploratory regressions of policy preference on the belief, behaviour, use and
# emotion blocks. Scratch work: nothing here is knitted into a report.
#
# The blocks are selected BY NAME, from the vectors the data layer already
# exports. They were positional slices to begin with (`pilot[,28:37]`), which
# is a trap in a dataset whose columns keep moving: that slice had already
# drifted onto ten columns, taking `betrokkenheid_1` along as a tenth "beleid".
# =============================================================================

library(here)
if (!exists("pilot")) source(here("R", "pilot2_data.R"))

beliefs       <- pilot[select_items("beliefs",       names(pilot))]
gedrag_beleid <- pilot[select_items("gedrag_beleid", names(pilot))]
beleid        <- pilot[unname(POLICY_COLUMNS)]
gebruik       <- pilot[unname(USE_COLUMNS)]

# The two belief items phrased as moral claims, against the twelve phrased in
# terms of consequences.
MORAL_BELIEFS <- c("beliefs_soci_1", "beliefs_soci_3")
beliefs_moral        <- beliefs[MORAL_BELIEFS]
beliefs_instrumental <- beliefs[setdiff(names(beliefs), MORAL_BELIEFS)]

# Every emotion x topic binary except "geen van deze", which is 1 exactly when
# the other three are 0 - a deterministic function of its neighbours, so it adds
# no information and makes the design matrix rank-deficient.
emotion_all <- setdiff(names(emotions_binary), "ResponseId")
emoties     <- pilot[grep("_geen_van_deze$", emotion_all, value = TRUE,
                          invert = TRUE)]


full <- cbind(beliefs, gedrag_beleid, gebruik, emoties)



model_beliefs <- lm(beleid$beleid_mdma ~  ., data = beliefs)
summary(model_beliefs)

model_moral_beliefs <- lm(beleid$beleid_mdma ~  ., data = beliefs_moral)
summary(model_moral_beliefs)

model_moral_instrumental <- lm(beleid$beleid_mdma ~  ., data = beliefs_instrumental)
summary(model_moral_instrumental)

model_beliefs <- lm(beleid$beleid_mdma ~  beliefs_heal_4 + beliefs_soci_3, data = beliefs)
summary(model_beliefs)






model_gedrag <- lm(beleid$beleid_mdma ~  ., data = gedrag_beleid)
summary(model_gedrag)

model_gebruik <- lm(beleid$beleid_mdma ~  ., data = gebruik)
summary(model_gebruik)

model_emoties <- lm(beleid$beleid_mdma ~  ., data = emoties)
summary(model_emoties)

model_full <- lm(beleid$beleid_mdma ~  ., data = full)
summary(model_full)







model_emoties_alcohol <- lm(beleid$beleid_alcohol ~  ., data = emoties)
summary(model_emoties_alcohol)

model_emoties_nicotine <- lm(beleid$beleid_nicotine ~  ., data = emoties)
summary(model_emoties_nicotine)

model_emoties_cocaine <- lm(beleid$beleid_cocaine ~  ., data = emoties)
summary(model_emoties_cocaine)

model_emoties_cannabis <- lm(beleid$beleid_cannabis ~  ., data = emoties)
summary(model_emoties_cannabis)




model_full <- lm(beleid$beleid_cannabis + beleid$beleid_mdma + beleid$beleid_psychedelica + beleid$beleid_cocaine + beleid$beleid_speed ~  ., data = full)
summary(model_full)

step(model_full, direction = "both")    


step_model <- lm(formula = beleid$beleid_cannabis + beleid$beleid_mdma + beleid$beleid_psychedelica + 
                   beleid$beleid_cocaine ~ beliefs_crim_3 + beliefs_heal_1 + 
                   beliefs_heal_2 + beliefs_heal_4 + beliefs_harm_2 + gebruik_cannabis + 
                   gebruik_mdma + gebruik_speed + gebruik_pijnstillers + alcohol_boos + 
                   alcohol_bang_bezorgd + alcohol_blij + tabak_bang_bezorgd + 
                   softdrugs_boos + harddrugs_blij + war_on_drugs_boos + war_on_drugs_blij + 
                   legalisering_van_drugs_boos, data = full)

step_model <- lm(formula = beleid$beleid_cannabis + beleid$beleid_mdma + beleid$beleid_psychedelica + 
                   beleid$beleid_cocaine + beleid$beleid_speed ~ beliefs_crim_3 + 
                   beliefs_heal_1 + beliefs_heal_2 + beliefs_heal_4 + beliefs_soci_4 + 
                   gedrag_beleid_3 + gebruik_cannabis + gebruik_mdma + gebruik_speed + 
                   alcohol_boos + softdrugs_boos + harddrugs_blij + war_on_drugs_boos + 
                   war_on_drugs_blij + legalisering_van_drugs_boos, data = full)

summary(step_model)
