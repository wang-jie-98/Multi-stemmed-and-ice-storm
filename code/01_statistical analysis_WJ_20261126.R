# 1. readying --------------------------------------------------------------------------------------
# setwd("~/path")
pacman::p_load(openxlsx, tidyverse, patchwork, glmmTMB, nlme, mgcv, DHARMa, performance, effects, effectsize, FactoMineR, MuMIn, piecewiseSEM)

# damage_1: total damage
# damage_2: uprooting
# damage_3: clear-bole broken
# damage_4: crown broken
# damage_5: branch broken

# 2. part1: multi-stemmed vs tree-damaged ----------------------------------------------------------
# __2.1 Q1: individual level -----------------------------------------------------------------------
load(file = "data/data_indi.rdata")
model_save <- data.frame(); model_list <- list(); data_anal <- data_indi

save_glmm <- function(model) {
  model_sum <- summary(get(model))
  call <- as.character(model_sum$call)
  ID <- c(1, nrow(model_sum$coefficients$cond), length(as.character(model_sum$varcor)[1]))
  model_save <- data.frame(formula = c(str_c(call[1], "(formula = ", call[2], ", family = ", call[4], ", data = ", call[3], ")"), rep(NA, max(ID) - 1)), 
                           fix_name = c(row.names(model_sum$coefficients$cond), rep(NA, max(ID) - ID[2])), 
                           fix_estimate = c(model_sum$coefficients$cond[, 1], rep(NA, max(ID) - ID[2])), 
                           fix_se = c(model_sum$coefficients$cond[, 2], rep(NA, max(ID) - ID[2])), 
                           fix_z_value = c(model_sum$coefficients$cond[, 3], rep(NA, max(ID) - ID[2])), 
                           fix_p_value = c(model_sum$coefficients$cond[, 4], rep(NA, max(ID) - ID[2])), 
                           R2_conditional = c(r2(get(model))[[1]], rep(NA, max(ID) - 1)), 
                           R2_marginal = c(r2(get(model))[[2]], rep(NA, max(ID) - 1)))
  row.names(model_save) <- NULL
  return(model_save)
}

save_gamm <- function(model) {
  model_sum <- summary(get(model))
  call <- as.character(model_sum$formula)
  ID <- c(1, nrow(model_sum$p.table))
  model_save <- data.frame(formula = c(str_c("gam(formula = ", call[2], " ", call[1], " ", call[3], ", family = binomial(link = \"cloglog\"), data = data_anal, method = \"REML\")"), rep(NA, max(ID) - 1)), 
                           fix_name = c(row.names(model_sum$p.table), rep(NA, max(ID) - ID[2])), 
                           fix_estimate = c(model_sum$p.table[, 1], rep(NA, max(ID) - ID[2])), 
                           fix_se = c(model_sum$p.table[, 2], rep(NA, max(ID) - ID[2])), 
                           fix_z_value = c(model_sum$p.table[, 3], rep(NA, max(ID) - ID[2])), 
                           fix_p_value = c(model_sum$p.table[, 4], rep(NA, max(ID) - ID[2])), 
                           R2_conditional = c(r2(get(model))[[1]], rep(NA, max(ID) - 1)), 
                           R2_marginal = c(rep(NA, max(ID))))
  row.names(model_save) <- NULL
  return(model_save)
}

# ____(1) damage_1 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ bin_stem + H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ bin_stem * H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- recalculateResiduals(simulateResiduals(model_01), group = data_anal$quadrat)
data_coord <- model_resid_01$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_01, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_01)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_1, n_stem - n_damage_1) ~ bin_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- recalculateResiduals(simulateResiduals(model_03), group = data_anal$quadrat)
data_coord <- model_resid_02$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_02, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_02)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(2) damage_2 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ bin_stem + H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ bin_stem * H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- recalculateResiduals(simulateResiduals(model_01), group = data_anal$quadrat)
data_coord <- model_resid_01$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_01, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_01)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_2, n_stem - n_damage_2) ~ bin_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- recalculateResiduals(simulateResiduals(model_03), group = data_anal$quadrat)
data_coord <- model_resid_02$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_02, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)

qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_02)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(3) damage_3 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ bin_stem + H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ bin_stem * H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- recalculateResiduals(simulateResiduals(model_01), group = data_anal$quadrat)
data_coord <- model_resid_01$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_01, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_01)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_3, n_stem - n_damage_3) ~ bin_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- recalculateResiduals(simulateResiduals(model_03), group = data_anal$quadrat)
data_coord <- model_resid_02$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_02, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_02)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(4) damage_4 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ bin_stem + H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ bin_stem * H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- recalculateResiduals(simulateResiduals(model_01), group = data_anal$quadrat)
data_coord <- model_resid_01$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_01, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_01)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_4, n_stem - n_damage_4) ~ bin_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- recalculateResiduals(simulateResiduals(model_03), group = data_anal$quadrat)
data_coord <- model_resid_02$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_02, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_02)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(5) damage_5 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ bin_stem + H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ bin_stem * H + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- recalculateResiduals(simulateResiduals(model_01), group = data_anal$quadrat)
data_coord <- model_resid_01$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_01, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_01)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_5, n_stem - n_damage_5) ~ bin_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- recalculateResiduals(simulateResiduals(model_03), group = data_anal$quadrat)
data_coord <- model_resid_02$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid_02, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)
qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(E), resid(model_resid_02)) + geom_smooth(method = "gam") + 
  qplot(data_anal |> group_by(quadrat) |> slice_head(n = 1) |> pull(N), resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(6) save results -----------------------------------------------------------------------------
save(model_list, file = "save/part1_indi_list.rdata")
write.xlsx(model_save, "save/part1_indi_data.xlsx")

rm(data_anal, data_indi, model_save, model_01, model_02, model_03, model_list, model_resid_01, model_resid_02, save_gamm, save_glmm)

# __2.2 Q2: species level --------------------------------------------------------------------------
load(file = "data/data_spec.rdata")
model_save <- data.frame(); model_list <- list(); data_anal <- data_spec

save_glmm <- function(model) {
  model_sum <- summary(get(model))
  call <- as.character(model_sum$call)
  ID <- c(1, nrow(model_sum$coefficients$cond))
  model_save <- data.frame(formula = c(str_c(call[1], "(formula = ", call[2], ", family = ", call[4], ", data = ", call[3], ")"), rep(NA, max(ID) - 1)), 
                           fix_name = c(row.names(model_sum$coefficients$cond), rep(NA, max(ID) - ID[2])), 
                           fix_estimate = c(model_sum$coefficients$cond[, 1], rep(NA, max(ID) - ID[2])), 
                           fix_se = c(model_sum$coefficients$cond[, 2], rep(NA, max(ID) - ID[2])), 
                           fix_z_value = c(model_sum$coefficients$cond[, 3], rep(NA, max(ID) - ID[2])), 
                           fix_p_value = c(model_sum$coefficients$cond[, 4], rep(NA, max(ID) - ID[2])), 
                           R2_conditional = c(r.squaredGLMM(get(model))[[2, 2]], rep(NA, max(ID) - 1)), 
                           R2_marginal = c(r.squaredGLMM(get(model))[[2, 1]], rep(NA, max(ID) - 1)))
  row.names(model_save) <- NULL
  return(model_save)
}

# ____(1) damage_1 ---------------------------------------------------------------------------------
# model construction and validation --
model_01 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model_01); r.squaredGLMM(model_01); allEffects(model_01) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_01)
# check_model(model_01); simulateResiduals(model_01) |> plot()

model_02 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal |> filter(n_tree > 17))
summary(model_02); r.squaredGLMM(model_02); allEffects(model_02) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_02)
# check_model(model_02); simulateResiduals(model_02) |> plot()

# save fitted models --
for (i in 1:2) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:2, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, save_glmm("model_01"), save_glmm("model_02"))

# ____(2) damage_2 ---------------------------------------------------------------------------------
# model construction and validation --
model_01 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model_01); r.squaredGLMM(model_01); allEffects(model_01) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_01)
# check_model(model_01); simulateResiduals(model_01) |> plot()

model_02 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal |> filter(n_tree > 17))
summary(model_02); r.squaredGLMM(model_02); allEffects(model_02) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_02)
# check_model(model_02); simulateResiduals(model_02) |> plot()

# save fitted models --
for (i in 1:2) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:2, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, save_glmm("model_01"), save_glmm("model_02"))
# ____(3) damage_3 ---------------------------------------------------------------------------------
# model construction and validation --
model_01 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model_01); r.squaredGLMM(model_01); allEffects(model_01) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_01)
# check_model(model_01); simulateResiduals(model_01) |> plot()

model_02 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal |> filter(n_tree > 17))
summary(model_02); r.squaredGLMM(model_02); allEffects(model_02) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_02)
# check_model(model_02); simulateResiduals(model_02) |> plot()

# save fitted models --
for (i in 1:2) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:2, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, save_glmm("model_01"), save_glmm("model_02"))

# ____(4) damage_4 ---------------------------------------------------------------------------------
# model construction and validation --
model_01 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model_01); r.squaredGLMM(model_01); allEffects(model_01) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_01)
# check_model(model_01); simulateResiduals(model_01) |> plot()

model_02 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal |> filter(n_tree > 17))
summary(model_02); r.squaredGLMM(model_02); allEffects(model_02) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_02)
# check_model(model_02); simulateResiduals(model_02) |> plot()

# save fitted models --
for (i in 1:2) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:2, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, save_glmm("model_01"), save_glmm("model_02"))

# ____(5) damage_5 ---------------------------------------------------------------------------------
# model construction and validation --
model_01 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model_01); r.squaredGLMM(model_01); allEffects(model_01) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_01)
# check_model(model_01); simulateResiduals(model_01) |> plot()

model_02 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal |> filter(n_tree > 17))
summary(model_02); r.squaredGLMM(model_02); allEffects(model_02) |> plot(multiline = TRUE, type = "response"); check_overdispersion(model_02)
# check_model(model_02); simulateResiduals(model_02) |> plot()

# save fitted models --
for (i in 1:2) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:2, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, save_glmm("model_01"), save_glmm("model_02"))

# ____(6) save results -----------------------------------------------------------------------------
save(model_list, file = "save/part1_spec_list.rdata")
write.xlsx(model_save, "save/part1_spec_data.xlsx")

rm(data_anal, data_spec, model_save, model_01, model_02, model_list, save_glmm)

# __2.3 Q3: community level ------------------------------------------------------------------------
load(file = "data/data_indi.rdata")
load(file = "data/data_comm.rdata")
model_save <- data.frame(); model_list <- list()
data_anal <- data_comm |> left_join(data_indi |> group_by(quadrat) |> select(H) |> mutate(H = mean(H)) |> slice_head(n = 1) |> ungroup())

save_glmm <- function(model) {
  model_sum <- summary(get(model))
  call <- as.character(model_sum$call)
  ID <- c(1, nrow(model_sum$coefficients$cond), length(as.character(model_sum$varcor)[1]))
  model_save <- data.frame(formula = c(str_c(call[1], "(formula = ", call[2], ", family = ", call[4], ", data = ", call[3], ")"), rep(NA, max(ID) - 1)), 
                           fix_name = c(row.names(model_sum$coefficients$cond), rep(NA, max(ID) - ID[2])), 
                           fix_estimate = c(model_sum$coefficients$cond[, 1], rep(NA, max(ID) - ID[2])), 
                           fix_se = c(model_sum$coefficients$cond[, 2], rep(NA, max(ID) - ID[2])), 
                           fix_z_value = c(model_sum$coefficients$cond[, 3], rep(NA, max(ID) - ID[2])), 
                           fix_p_value = c(model_sum$coefficients$cond[, 4], rep(NA, max(ID) - ID[2])), 
                           R2_conditional = c(r2(get(model))[[1]], rep(NA, max(ID) - 1)), 
                           R2_marginal = c(r2(get(model))[[2]], rep(NA, max(ID) - 1)))
  row.names(model_save) <- NULL
  return(model_save)
}

save_gamm <- function(model) {
  model_sum <- summary(get(model))
  call <- as.character(model_sum$formula)
  ID <- c(1, nrow(model_sum$p.table))
  model_save <- data.frame(formula = c(str_c("gam(formula = ", call[2], " ", call[1], " ", call[3], ", family = binomial, data = data_anal, method = \"REML\")"), rep(NA, max(ID) - 1)), 
                           fix_name = c(row.names(model_sum$p.table), rep(NA, max(ID) - ID[2])), 
                           fix_estimate = c(model_sum$p.table[, 1], rep(NA, max(ID) - ID[2])), 
                           fix_se = c(model_sum$p.table[, 2], rep(NA, max(ID) - ID[2])), 
                           fix_z_value = c(model_sum$p.table[, 3], rep(NA, max(ID) - ID[2])), 
                           fix_p_value = c(model_sum$p.table[, 4], rep(NA, max(ID) - ID[2])), 
                           R2_conditional = c(r2(get(model))[[1]], rep(NA, max(ID) - 1)), 
                           R2_marginal = c(rep(NA, max(ID))))
  row.names(model_save) <- NULL
  return(model_save)
}

# ____(1) damage_1 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ avg_stem + H + (1 | site/plot), family = binomial, data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_1, n_stem - n_damage_1) ~ avg_stem * H + (1 | site/plot), family = binomial, data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- simulateResiduals(model_01)
testSpatialAutocorrelation(model_resid_01, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_01)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_1, n_stem - n_damage_1) ~ avg_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- simulateResiduals(model_03)
testSpatialAutocorrelation(model_resid_02, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_02)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(2) damage_2 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ avg_stem + H + (1 | site/plot), family = binomial, data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_2, n_stem - n_damage_2) ~ avg_stem * H + (1 | site/plot), family = binomial, data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- simulateResiduals(model_01)
testSpatialAutocorrelation(model_resid_01, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_01)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_2, n_stem - n_damage_2) ~ avg_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- simulateResiduals(model_03)
testSpatialAutocorrelation(model_resid_02, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_02)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(3) damage_3 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ avg_stem + H + (1 | site/plot), family = binomial, data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_3, n_stem - n_damage_3) ~ avg_stem * H + (1 | site/plot), family = binomial, data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- simulateResiduals(model_01)
testSpatialAutocorrelation(model_resid_01, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_01)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_3, n_stem - n_damage_3) ~ avg_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- simulateResiduals(model_03)
testSpatialAutocorrelation(model_resid_02, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_02)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(4) damage_4 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ avg_stem + H + (1 | site/plot), family = binomial, data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ avg_stem * H + (1 | site/plot), family = binomial, data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- simulateResiduals(model_01)
testSpatialAutocorrelation(model_resid_01, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_01)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_4, n_stem - n_damage_4) ~ avg_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- simulateResiduals(model_03)
testSpatialAutocorrelation(model_resid_02, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_02)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(5) damage_5 ---------------------------------------------------------------------------------
# model without coordinates --
model_01 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ avg_stem + H + (1 | site/plot), family = binomial, data = data_anal)
model_02 <- glmmTMB(cbind(n_damage_5, n_stem - n_damage_5) ~ avg_stem * H + (1 | site/plot), family = binomial, data = data_anal)
anova(model_01, model_02)
allEffects(model_01) |> plot(multiline = TRUE, type = "response")
allEffects(model_02) |> plot(multiline = TRUE, type = "response")
summary(model_01); r2(model_01); check_overdispersion(model_01); # select the model without interaction terms

model_resid_01 <- simulateResiduals(model_01)
testSpatialAutocorrelation(model_resid_01, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_01)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_01)) + geom_smooth(method = "gam")

# model with coordinates --
model_03 <- gam(cbind(n_damage_5, n_stem - n_damage_5) ~ avg_stem + H + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
set.seed(1998); gam.check(model_03)
summary(model_03); r2(model_03); check_overdispersion(model_03)

model_resid_02 <- simulateResiduals(model_03)
testSpatialAutocorrelation(model_resid_02, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid_02)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid_02)) + geom_smooth(method = "gam")

# save fitted models --
for (i in 1:3) {model_list <- append(model_list, list(get(str_c("model_", str_pad(1:3, 2, side = "left", pad = "0"))[i])))}; rm(i)
model_save <- bind_rows(model_save, bind_rows(save_glmm("model_01"), save_glmm("model_02"), save_gamm("model_03")))

# ____(6) save results -----------------------------------------------------------------------------
save(model_list, file = "save/part1_comm_list.rdata")
write.xlsx(model_save, "save/part1_comm_data.xlsx")

rm(data_anal, data_comm, data_indi, model_save, model_01, model_02, model_03, model_list, model_resid_01, model_resid_02, save_gamm, save_glmm)

# 3. part2: multi-stemmed & related-factors --------------------------------------------------------
load(file = "data/data_indi.rdata")

# __3.1 principal component analysis ---------------------------------------------------------------
# ____(1) original dataset -------------------------------------------------------------------------
data_PCA_T <- data_indi |> group_by(quadrat) |> select(quadrat, T_SLA, T_LeafN, T_SM, T_SL, T_SW, T_DA, T_Hmax, T_RDmax, T_WD, T_P50) |> 
  mutate(T_DA = ifelse(T_DA == "Anemochory", 0, 1)) |> mutate(across(T_SLA:T_P50, ~ mean(., na.rm = TRUE))) |> 
  slice_head(n = 1) |> ungroup() |> column_to_rownames("quadrat")
data_PCA_T <- FactoMineR::PCA(data_PCA_T, scale.unit = TRUE, ncp = 10); summary(data_PCA_T)

# ____(2) imputed dataset --------------------------------------------------------------------------
data_PCA_F <- data_indi |> group_by(quadrat) |> select(quadrat, F_SLA, F_LeafN, F_SM, F_SL, F_SW, F_DA, F_Hmax, F_RDmax, F_WD, F_P50) |> 
  mutate(F_DA = ifelse(F_DA == "Anemochory", 0, 1)) |> mutate(across(F_SLA:F_P50, ~ mean(., na.rm = TRUE))) |> 
  slice_head(n = 1) |> ungroup() |> column_to_rownames("quadrat")
data_PCA_F <- FactoMineR::PCA(data_PCA_F, scale.unit = TRUE, ncp = 10); summary(data_PCA_F)

# ____(3) saving results ---------------------------------------------------------------------------
data_PCA <- list(data_PCA_T, data_PCA_F)
save(data_PCA, file = "data/data_PCA.rdata")

data_mult <- data_indi |> mutate(n_tree = n_stem) |> select(quadrat:altitude, n_tree, contains("n_d"), H:NMB, n_stem, T_DA:F_LeafN) |> 
  group_by(quadrat) |> mutate(forest_age = case_when(forest_age == "ESF" ~ 1, forest_age == "LSF" ~ 2, TRUE ~ 3)) |> 
  mutate(T_DA = ifelse(T_DA == "Anemochory", 0, 1), F_DA = ifelse(F_DA == "Anemochory", 0, 1)) |> mutate(across(T_DA:F_LeafN, ~ mean(., na.rm = TRUE))) |> 
  mutate(across(n_tree:n_damage_5, ~ sum(.)), across(H:n_stem, ~ mean(.))) |> slice_head(n = 1) |> ungroup() |> 
  left_join(data_PCA_T$ind$coord[, 1:2] |> as_tibble(rownames = "quadrat") |> rename("T_Trait_PC1" = "Dim.1", "T_Trait_PC2" = "Dim.2")) |> 
  left_join(data_PCA_F$ind$coord[, 1:2] |> as_tibble(rownames = "quadrat") |> rename("F_Trait_PC1" = "Dim.1", "F_Trait_PC2" = "Dim.2")) |> 
  select(quadrat:N, n_tree:n_stem, altitude, forest_age, contains("T_"), contains("F_")); data_mult
save(data_mult, file = "data/data_mult.rdata")

rm(data_indi, data_PCA, data_PCA_F, data_PCA_T)

# __3.2 correlation test ---------------------------------------------------------------------------
# ____(1) original dataset -------------------------------------------------------------------------
data_set <- data_mult |> select(n_stem, H:NMB, altitude, forest_age, contains("T_T"))

corr <- cor(data_set, use = "pairwise.complete.obs")
pval <- ggcorrplot::cor_pmat(data_set)
ggcorrplot::ggcorrplot(corr, lab = TRUE, p.mat = pval, sig.level = 0.05)

model <- lme4::lmer(n_stem ~ H + BA + NMB + T_Trait_PC1 + T_Trait_PC2 + altitude + forest_age + (1 | site), data = data_mult)
print(sort(car::vif(model), decreasing = TRUE)); rm(model)

model_01 <- glmmTMB(n_stem ~ H + BA + NMB + T_Trait_PC1 + T_Trait_PC2 + altitude + forest_age + (1 | site/plot), data = data_mult)
model_02 <- glmmTMB(n_stem ~ H + BA +       T_Trait_PC1 + T_Trait_PC2 + altitude + forest_age + (1 | site/plot), data = data_mult)
summary(model_01); summary(model_02)
glmmTMB(n_stem ~ altitude + (1 | site/plot), data = data_mult) |> summary()

# ____(2) imputed dataset --------------------------------------------------------------------------
data_set <- data_mult |> select(n_stem, H:NMB, altitude, forest_age, contains("F_T"))

corr <- cor(data_set, use = "pairwise.complete.obs")
pval <- ggcorrplot::cor_pmat(data_set)
ggcorrplot::ggcorrplot(corr, lab = TRUE, p.mat = pval, sig.level = 0.05)

model <- lme4::lmer(n_stem ~ H + BA + NMB + F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + (1 | site), data = data_mult)
print(sort(car::vif(model), decreasing = TRUE)); rm(model)

model_01 <- glmmTMB(n_stem ~ H + BA + NMB + F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + (1 | site/plot), data = data_mult)
model_02 <- glmmTMB(n_stem ~ H + BA +       F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + (1 | site/plot), data = data_mult)
summary(model_01); summary(model_02)
glmmTMB(n_stem ~ altitude + (1 | site/plot), data = data_mult) |> summary()

rm(corr, data_mult, data_set, pval, model_01, model_02, cor_vif)

# __3.3 multivariate analysis ----------------------------------------------------------------------
load(file = "data/data_mult.rdata")

scale_z <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

data_anal <- data_mult |> select(quadrat:N, H:forest_age, contains("Trait")) |> mutate(across(H:F_Trait_PC2, ~ scale_z(.)))
data_coef <- data.frame()

# ____(1) original dataset -------------------------------------------------------------------------
# full model --
model_all <- gam(n_stem ~ H + BA + T_Trait_PC1 + T_Trait_PC2 + altitude + forest_age + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_anal, method = "REML")
save(model_all, file = "save/part2_MuMIn_all_T.rdata")
# load(file = "save/part2_MuMIn_all_T.rdata")
set.seed(1998); gam.check(model_all)
summary(model_all); r2(model_all)

model_resid <- simulateResiduals(model_all)
testSpatialAutocorrelation(model_resid, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid)) + geom_smooth(method = "gam")

# model averaging --
model_set <- dredge(model_all, trace = 2, options(na.action = "na.fail"))
save(model_set, file = "save/part2_MuMIn_set_T.rdata")
# load(file = "save/part2_MuMIn_set_T.rdata")
subset(model_set, delta < 2)
model_avg <- model.avg(model_set, delta < 2)
summary(model_avg); sw(model_avg); barplot(t(sw(model_avg)), horiz = TRUE)

# standardization coefficient --
data_coef <- bind_rows(data_coef, 
  summary(model_avg)$coefmat.full |> as.data.frame() |> set_names("Estimate", "SE", "Adj_SE", "Z_value", "P_value") |> rownames_to_column("Var") |> 
    mutate(Var = str_remove(Var, "T_")) |> modify_if( ~ is.numeric(.), ~ round(., 4)) |> filter(!str_detect(Var, "Intercept"), !str_detect(Var, "site"), !str_detect(Var, "te")) |> 
    mutate(Var = factor(Var, levels = c("altitude", "forest_age", "H", "BA", "Trait_PC1", "Trait_PC2"), labels = c("Elevation", "Forest stand", "H", "BA", "trait PC1", "trait PC2"))) |> 
    arrange(desc(Var)) |> mutate(ratio = abs(Estimate) / sum(abs(Estimate))) |> mutate(cum_ratio = lag(cumsum(ratio))) |> 
    mutate(cum_ratio = ifelse(is.na(cum_ratio), 0, cum_ratio)) |> mutate(cum_ratio = cum_ratio + ratio / 2) |> 
    mutate(Symbol = case_when(P_value > 0.1 ~ "", P_value > 0.05 ~ "†", P_value > 0.01  ~ "*", P_value > 0.001 ~ "**", P_value <= 0.001 ~ "***")) |>  
    mutate(Var1 = str_c(Var, Symbol, sep = " ")) |> mutate(P_value = replace(P_value, P_value ==  0 , "< 0.001")) |> 
    mutate(Var2 = c("", "trait PC1", "BA", "H", "Forest stand", "Elevation")) |> mutate(type = "original_full"), 
  summary(model_avg)$coefmat.subset |> as.data.frame() |> set_names("Estimate", "SE", "Adj_SE", "Z_value", "P_value") |> rownames_to_column("Var") |> 
    mutate(Var = str_remove(Var, "T_")) |> modify_if( ~ is.numeric(.), ~ round(., 4)) |> filter(!str_detect(Var, "Intercept"), !str_detect(Var, "site"), !str_detect(Var, "te")) |> 
    mutate(Var = factor(Var, levels = c("altitude", "forest_age", "H", "BA", "Trait_PC1", "Trait_PC2"), labels = c("Elevation", "Forest stand", "H", "BA", "trait PC1", "trait PC2"))) |> 
    arrange(desc(Var)) |> mutate(ratio = abs(Estimate) / sum(abs(Estimate))) |> mutate(cum_ratio = lag(cumsum(ratio))) |> 
    mutate(cum_ratio = ifelse(is.na(cum_ratio), 0, cum_ratio)) |> mutate(cum_ratio = cum_ratio + ratio / 2) |> 
    mutate(Symbol = case_when(P_value > 0.1 ~ "", P_value > 0.05 ~ "†", P_value > 0.01  ~ "*", P_value > 0.001 ~ "**", P_value <= 0.001 ~ "***")) |>  
    mutate(Var1 = str_c(Var, Symbol, sep = " ")) |> mutate(P_value = replace(P_value, P_value ==  0 , "< 0.001")) |> 
    mutate(Var2 = c("", "trait PC1", "BA", "H", "Forest stand", "Elevation")) |> mutate(type = "original_subset")
); data_coef

# ____(2) imputed dataset --------------------------------------------------------------------------
# full model --
model_all <- gam(n_stem ~ H + BA + F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_anal, method = "REML")
save(model_all, file = "save/part2_MuMIn_all_F.rdata")
# load(file = "save/part2_MuMIn_all_F.rdata")
set.seed(1998); gam.check(model_all)
summary(model_all); r2(model_all)

model_resid <- simulateResiduals(model_all)
testSpatialAutocorrelation(model_resid, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")
qplot(data_anal$E, resid(model_resid)) + geom_smooth(method = "gam") + qplot(data_anal$N, resid(model_resid)) + geom_smooth(method = "gam")

# model averaging --
model_set <- dredge(model_all, trace = 2, options(na.action = "na.fail"))
save(model_set, file = "save/part2_MuMIn_set_F.rdata")
# load(file = "save/part2_MuMIn_set_F.rdata")
subset(model_set, delta < 2)
model_avg <- model.avg(model_set, delta < 2)
summary(model_avg); sw(model_avg); barplot(t(sw(model_avg)), horiz = TRUE)

# standardization coefficient --
data_coef <- bind_rows(data_coef, 
  summary(model_avg)$coefmat.full |> as.data.frame() |> set_names("Estimate", "SE", "Adj_SE", "Z_value", "P_value") |> rownames_to_column("Var") |> 
    mutate(Var = str_remove(Var, "F_")) |> modify_if( ~ is.numeric(.), ~ round(., 4)) |> filter(!str_detect(Var, "Intercept"), !str_detect(Var, "site"), !str_detect(Var, "te")) |> 
    mutate(Var = factor(Var, levels = c("altitude", "forest_age", "H", "BA", "Trait_PC1", "Trait_PC2"), labels = c("Elevation", "Forest stand", "H", "BA", "trait PC1", "trait PC2"))) |> 
    arrange(desc(Var)) |> mutate(ratio = abs(Estimate) / sum(abs(Estimate))) |> mutate(cum_ratio = lag(cumsum(ratio))) |> 
    mutate(cum_ratio = ifelse(is.na(cum_ratio), 0, cum_ratio)) |> mutate(cum_ratio = cum_ratio + ratio / 2) |> 
    mutate(Symbol = case_when(P_value > 0.1 ~ "", P_value > 0.05 ~ "†", P_value > 0.01  ~ "*", P_value > 0.001 ~ "**", P_value <= 0.001 ~ "***")) |>  
    mutate(Var1 = str_c(Var, Symbol, sep = " ")) |> mutate(P_value = replace(P_value, P_value ==  0 , "< 0.001")) |> 
    mutate(Var2 = c("", "trait PC1", "BA", "H", "Forest stand", "Elevation")) |> mutate(type = "imputed_full"), 
  summary(model_avg)$coefmat.subset |> as.data.frame() |> set_names("Estimate", "SE", "Adj_SE", "Z_value", "P_value") |> rownames_to_column("Var") |> 
    mutate(Var = str_remove(Var, "F_")) |> modify_if( ~ is.numeric(.), ~ round(., 4)) |> filter(!str_detect(Var, "Intercept"), !str_detect(Var, "site"), !str_detect(Var, "te")) |> 
    mutate(Var = factor(Var, levels = c("altitude", "forest_age", "H", "BA", "Trait_PC1", "Trait_PC2"), labels = c("Elevation", "Forest stand", "H", "BA", "trait PC1", "trait PC2"))) |> 
    arrange(desc(Var)) |> mutate(ratio = abs(Estimate) / sum(abs(Estimate))) |> mutate(cum_ratio = lag(cumsum(ratio))) |> 
    mutate(cum_ratio = ifelse(is.na(cum_ratio), 0, cum_ratio)) |> mutate(cum_ratio = cum_ratio + ratio / 2) |> 
    mutate(Symbol = case_when(P_value > 0.1 ~ "", P_value > 0.05 ~ "†", P_value > 0.01  ~ "*", P_value > 0.001 ~ "**", P_value <= 0.001 ~ "***")) |>  
    mutate(Var1 = str_c(Var, Symbol, sep = " ")) |> mutate(P_value = replace(P_value, P_value ==  0 , "< 0.001")) |> 
    mutate(Var2 = c("", "trait PC1", "BA", "H", "Forest stand", "Elevation")) |> mutate(type = "imputed_subset")
); data_coef

# ____(3) saving results ---------------------------------------------------------------------------
save(data_coef, file = "save/part2_MuMIn_data.rdata")
write.xlsx(data_coef, "save/part2_MuMIn_data.xlsx")
rm(data_anal, data_coef, data_mult, model_set, model_all, model_avg, model_resid, scale_z)

# 4. part3: multi-stemmed & related-factors vs tree-damaged ----------------------------------------
# __4.1 structural equation model ------------------------------------------------------------------
load(file = "data/data_mult.rdata")

scale_z <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

data_anal <- data_mult |> select(quadrat:forest_age, contains("F_Trait")) |> mutate(across(H:F_Trait_PC2, ~ scale_z(.))) |> rename("Trait_PC1" = "F_Trait_PC1", "Trait_PC2" = "F_Trait_PC2")
model_save <- data.frame(); model_list <- list()

# ______(1) damage_1 -------------------------------------------------------------------------------
data_sem <- data.frame(DR = data_anal$n_damage_1/data_anal$n_tree, n_stem = data_anal$n_tree, site = data_anal$site, site_plot = data_anal$site_plot, E = data_anal$E, N = data_anal$N, 
  alti1 = data_anal$altitude, alti2 = NA, stan = data_anal$forest_age, PC1 = data_anal$Trait_PC1, PC2 = data_anal$Trait_PC2, H = data_anal$H, BA = data_anal$BA, stem = data_anal$n_stem)
poly_alti <- poly(data_sem$alti1, 2, raw = TRUE); data_sem$alti1 <- poly_alti[, 1]; data_sem$alti2 <- poly_alti[, 2]

# piecewise SEMs --
model_sem <- psem(gam(DR ~   alti2 + stan + PC1 + PC2 + H + BA + stem + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML", family = binomial, weight = n_stem), 
                  gam(stem ~ alti1 + stan + PC1 + H + BA + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(H ~    alti1 + stan + PC1 + PC2 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(BA ~   alti1 + stan + PC1 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  H %~~% BA); model_list <- append(model_list, list(model_sem))

model_sem <- summary(model_sem); model_list <- append(model_list, list(model_sem))

# save results --
model_save <- bind_rows(model_save, bind_cols(model_sem$coefficients[, 1:7] |> mutate(DR = "DR_total") |> filter(!str_detect(Predictor, "s\\(")), 
  bind_rows(model_sem$ChiSq, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$Cstat, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$R2, data.frame(del = rep(NA, 20 - nrow(model_sem$R2)))) |> select(!del)) |> 
  set_names("Response_1", "Predictor", "Estimate", "Std_Error", "DF", "Crit_Value", "P_Value_1", "DR", 
    "Chisq", "df_1", "P_Value_2", "Fisher_C", "df_2", "P_Value_3", "Response_2", "family", "link", "method", "R_squared"))

# ______(2) damage_2 -------------------------------------------------------------------------------
data_sem <- data.frame(DR = data_anal$n_damage_2/data_anal$n_tree, n_stem = data_anal$n_tree, site = data_anal$site, site_plot = data_anal$site_plot, E = data_anal$E, N = data_anal$N, 
  alti1 = data_anal$altitude, alti2 = NA, stan = data_anal$forest_age, PC1 = data_anal$Trait_PC1, PC2 = data_anal$Trait_PC2, H = data_anal$H, BA = data_anal$BA, stem = data_anal$n_stem)
poly_alti <- poly(data_sem$alti1, 2, raw = TRUE); data_sem$alti1 <- poly_alti[, 1]; data_sem$alti2 <- poly_alti[, 2]

# piecewise SEMs --
model_sem <- psem(gam(DR ~   alti2 + stan + PC1 + PC2 + H + BA + stem + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML", family = binomial, weight = n_stem), 
                  gam(stem ~ alti1 + stan + PC1 + H + BA + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(H ~    alti1 + stan + PC1 + PC2 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(BA ~   alti1 + stan + PC1 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  H %~~% BA); model_list <- append(model_list, list(model_sem))

model_sem <- summary(model_sem); model_list <- append(model_list, list(model_sem))

# save results --
model_save <- bind_rows(model_save, bind_cols(model_sem$coefficients[, 1:7] |> mutate(DR = "DR_total") |> filter(!str_detect(Predictor, "s\\(")), 
  bind_rows(model_sem$ChiSq, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$Cstat, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$R2, data.frame(del = rep(NA, 20 - nrow(model_sem$R2)))) |> select(!del)) |> 
  set_names("Response_1", "Predictor", "Estimate", "Std_Error", "DF", "Crit_Value", "P_Value_1", "DR", 
    "Chisq", "df_1", "P_Value_2", "Fisher_C", "df_2", "P_Value_3", "Response_2", "family", "link", "method", "R_squared"))

# ______(3) damage_3 -------------------------------------------------------------------------------
data_sem <- data.frame(DR = data_anal$n_damage_3/data_anal$n_tree, n_stem = data_anal$n_tree, site = data_anal$site, site_plot = data_anal$site_plot, E = data_anal$E, N = data_anal$N, 
  alti1 = data_anal$altitude, alti2 = NA, stan = data_anal$forest_age, PC1 = data_anal$Trait_PC1, PC2 = data_anal$Trait_PC2, H = data_anal$H, BA = data_anal$BA, stem = data_anal$n_stem)
poly_alti <- poly(data_sem$alti1, 2, raw = TRUE); data_sem$alti1 <- poly_alti[, 1]; data_sem$alti2 <- poly_alti[, 2]

# piecewise SEMs --
model_sem <- psem(gam(DR ~   alti2 + stan + PC1 + PC2 + H + BA + stem + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML", family = binomial, weight = n_stem), 
                  gam(stem ~ alti1 + stan + PC1 + H + BA + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(H ~    alti1 + stan + PC1 + PC2 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(BA ~   alti1 + stan + PC1 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  H %~~% BA); model_list <- append(model_list, list(model_sem))

model_sem <- summary(model_sem); model_list <- append(model_list, list(model_sem))

# save results --
model_save <- bind_rows(model_save, bind_cols(model_sem$coefficients[, 1:7] |> mutate(DR = "DR_total") |> filter(!str_detect(Predictor, "s\\(")), 
  bind_rows(model_sem$ChiSq, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$Cstat, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$R2, data.frame(del = rep(NA, 20 - nrow(model_sem$R2)))) |> select(!del)) |> 
  set_names("Response_1", "Predictor", "Estimate", "Std_Error", "DF", "Crit_Value", "P_Value_1", "DR", 
    "Chisq", "df_1", "P_Value_2", "Fisher_C", "df_2", "P_Value_3", "Response_2", "family", "link", "method", "R_squared"))

# ______(4) damage_4 -------------------------------------------------------------------------------
data_sem <- data.frame(DR = data_anal$n_damage_4/data_anal$n_tree, n_stem = data_anal$n_tree, site = data_anal$site, site_plot = data_anal$site_plot, E = data_anal$E, N = data_anal$N, 
  alti1 = data_anal$altitude, alti2 = NA, stan = data_anal$forest_age, PC1 = data_anal$Trait_PC1, PC2 = data_anal$Trait_PC2, H = data_anal$H, BA = data_anal$BA, stem = data_anal$n_stem)
poly_alti <- poly(data_sem$alti1, 2, raw = TRUE); data_sem$alti1 <- poly_alti[, 1]; data_sem$alti2 <- poly_alti[, 2]

# piecewise SEMs --
model_sem <- psem(gam(DR ~   alti2 + stan + PC1 + PC2 + H + BA + stem + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML", family = binomial, weight = n_stem), 
                  gam(stem ~ alti1 + stan + PC1 + H + BA + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(H ~    alti1 + stan + PC1 + PC2 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(BA ~   alti1 + stan + PC1 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  H %~~% BA); model_list <- append(model_list, list(model_sem))

model_sem <- summary(model_sem); model_list <- append(model_list, list(model_sem))

# save results --
model_save <- bind_rows(model_save, bind_cols(model_sem$coefficients[, 1:7] |> mutate(DR = "DR_total") |> filter(!str_detect(Predictor, "s\\(")), 
  bind_rows(model_sem$ChiSq, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$Cstat, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$R2, data.frame(del = rep(NA, 20 - nrow(model_sem$R2)))) |> select(!del)) |> 
  set_names("Response_1", "Predictor", "Estimate", "Std_Error", "DF", "Crit_Value", "P_Value_1", "DR", 
    "Chisq", "df_1", "P_Value_2", "Fisher_C", "df_2", "P_Value_3", "Response_2", "family", "link", "method", "R_squared"))

# ______(5) damage_5 -------------------------------------------------------------------------------
data_sem <- data.frame(DR = data_anal$n_damage_5/data_anal$n_tree, n_stem = data_anal$n_tree, site = data_anal$site, site_plot = data_anal$site_plot, E = data_anal$E, N = data_anal$N, 
  alti1 = data_anal$altitude, alti2 = NA, stan = data_anal$forest_age, PC1 = data_anal$Trait_PC1, PC2 = data_anal$Trait_PC2, H = data_anal$H, BA = data_anal$BA, stem = data_anal$n_stem)
poly_alti <- poly(data_sem$alti1, 2, raw = TRUE); data_sem$alti1 <- poly_alti[, 1]; data_sem$alti2 <- poly_alti[, 2]

# piecewise SEMs --
model_sem <- psem(gam(DR ~   alti2 + stan + PC1 + PC2 + H + BA + stem + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML", family = binomial, weight = n_stem), 
                  gam(stem ~ alti1 + stan + PC1 + H + BA + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(H ~    alti1 + stan + PC1 + PC2 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  gam(BA ~   alti1 + stan + PC1 + s(E) + s(N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_sem, method = "REML"), 
                  H %~~% BA); model_list <- append(model_list, list(model_sem))

model_sem <- summary(model_sem); model_list <- append(model_list, list(model_sem))

# save results --
model_save <- bind_rows(model_save, bind_cols(model_sem$coefficients[, 1:7] |> mutate(DR = "DR_total") |> filter(!str_detect(Predictor, "s\\(")), 
  bind_rows(model_sem$ChiSq, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$Cstat, data.frame(del = rep(NA, 19))) |> select(!del), 
  bind_rows(model_sem$R2, data.frame(del = rep(NA, 20 - nrow(model_sem$R2)))) |> select(!del)) |> 
  set_names("Response_1", "Predictor", "Estimate", "Std_Error", "DF", "Crit_Value", "P_Value_1", "DR", 
    "Chisq", "df_1", "P_Value_2", "Fisher_C", "df_2", "P_Value_3", "Response_2", "family", "link", "method", "R_squared"))

# ______(6) save results ---------------------------------------------------------------------------
save(model_list, "save/part3_SEM_list.rdata")
write.xlsx(model_save, "save/part3_SEM_data.xlsx")

rm(data_anal, data_mult, data_sem, model_save, poly_alti, model_list, model_sem, scale_z)
