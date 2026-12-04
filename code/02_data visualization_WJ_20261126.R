# 00. readying -------------------------------------------------------------------------------------
# setwd("~/path")
pacman::p_load(openxlsx, tidyverse, ggimage, ggsci, cowplot, patchwork, glmmTMB, mgcv, MuMIn, performance, emmeans, DHARMa)

# load theme --
Sylvan <- theme(
  text = element_text(family = "serif", size = 6, colour = "#000000"),
  plot.title = element_text(size = 10, face = "bold"),
  plot.subtitle = element_text(size = 9),
  plot.caption = element_text(size = 8),
  axis.title = element_text(size = 10),
  axis.title.x = element_text(margin = margin(t = 0)),
  axis.title.y = element_text(margin = margin(r = 2)),
  axis.text = element_text(size = 9, colour = "#000000"),
  axis.ticks = element_line(colour = "#000000", linewidth = 0.3),
  # axis.line = element_line(colour = "#000000", size = 0.3),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  panel.background = element_rect(fill = "#ffffff", colour = NA),
  panel.border = element_rect(fill = NA, colour = "#000000", linewidth = 0.8),
  legend.title = element_text(face = "bold", size = 10),
  legend.text = element_text(size = 9),
  legend.position = "right",
  legend.background = element_rect(fill = "#ffffff", colour = NA),
  legend.key = element_rect(fill = "#ffffff", colour = NA),
  plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")
)

# 01. figure 1 -------------------------------------------------------------------------------------
# __1.1 Fig 1A -------------------------------------------------------------------------------------
# use PPT for drawing --

# __1.2 Fig 1B -------------------------------------------------------------------------------------
# use PPT for drawing --

# __1.3 Fig 1C -------------------------------------------------------------------------------------
# use PPT for drawing --

# __1.4 Fig 1D -------------------------------------------------------------------------------------
# use PPT for drawing --

# 02. figure 2 -------------------------------------------------------------------------------------
# __2.1 Fig 2A -------------------------------------------------------------------------------------
load(file = "save/part1_indi_list.rdata")

model <- model_list[[3]]; summary(model); r2(model)
data <- emmeans(model, ~ bin_stem, type = "response") |> data.frame() |> set_names("type", "estimate", "SE", "df", "CI_min", "CI_max")

p1 <- ggplot(data) + 
  geom_line(aes(x = type, y = estimate, group = 1), color = "#005f80", linewidth = 1) + 
  geom_segment(aes(x = type, y = estimate - SE, xend = type, yend = estimate + SE), color = "#f48a02", linewidth = 1) + 
  geom_point(aes(x = type, y = estimate), size = 3.6, fill = "#ffffff", shape = 21) + 
  scale_x_discrete(labels = c("single-stemmed    ", "    multi-stemmed")) + 
  scale_y_continuous(limits = c(0.06, 0.12), breaks = c(0.06, 0.09, 0.12), labels = c("6", "9", "12")) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = −0.299 ± 0.029"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression("Adj. "*italic(R)^2*" = 0.31"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  labs(x = "Stem category", y = NULL) + 
  Sylvan; p1

# __2.2 Fig 2B -------------------------------------------------------------------------------------
load(file = "data/data_spec.rdata")
load(file = "save/part1_spec_list.rdata")

data_anal <- data_spec; model <- model_list[[2]]
summary(model); r.squaredGLMM(model); parameters::model_parameters(model, standardize = "refit") |> data.frame()
data_anal |> filter(n_tree > 17) |> summarise(min = min(avg_stem), max = max(avg_stem))
data <- effects::allEffects(model, xlevels = list(avg_stem = seq(1.00, 2.4, 0.001)))[[1]] |> as.data.frame()

p2 <- ggplot() + 
  geom_point(data = data_anal |> filter(n_tree > 17), aes(x = avg_stem, y = n_damage_1/n_stem), color = "#bfbfbf", shape = 16, size = 1.6, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = avg_stem, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = avg_stem, y = fit), color = "#aa71a4") + 
  scale_x_continuous(limits = c(1, 2.4), breaks = c(1, 1.7, 2.4)) + 
  scale_y_continuous(limits = c(0, 0.6), breaks = c(0, 0.3, 0.6), labels = c("0", "30", "60")) + 
  labs(x = "Stem abundance", y = NULL) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = −0.498 ± 0.110"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression(italic(R)[c]^2*" = 0.99, "*italic(R)[m]^2*" = 0.26"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  Sylvan; p2

# __2.3 Fig 2C -------------------------------------------------------------------------------------
load(file = "data/data_indi.rdata")
load(file = "data/data_comm.rdata")
load(file = "save/part1_comm_list.rdata")

data_anal <- data_comm |> left_join(data_indi |> group_by(quadrat) |> select(H) |> mutate(H = mean(H)) |> slice_head(n = 1) |> ungroup())
model <- model_list[[3]]
summary(model); r2(model); parameters::model_parameters(model, standardize = "refit") |> data.frame()
data_anal |> summarise(min = min(avg_stem), max = max(avg_stem))
data <- data.frame(avg_stem = seq(1, 2.8, 0.001), H = mean(data_anal$H), E = mean(data_anal$E), N = mean(data_anal$N), site = "x1", site_plot = "x1_A")
pred <- predict(model, data, type = "response", se.fit = TRUE)
data$fit <- pred$fit
data$se <- pred$se.fit
data$lower <- pred$fit - 1.96*pred$se.fit
data$upper <- pred$fit + 1.96*pred$se.fit

p3 <- ggplot() + 
  geom_hex(data = data_anal, aes(x = avg_stem, y = n_damage_1/n_stem), bins = 20, linewidth = 0.3) + 
  scale_fill_gradientn(colors = c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")) + 
  geom_ribbon(data = data, aes(x = avg_stem, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = avg_stem, y = fit), color = "#aa71a4") + 
  scale_x_continuous(limits = c(1, 2.8), breaks = c(1, 1.9, 2.8)) + 
  scale_y_continuous(limits = c(0, 0.8), breaks = c(0, 0.4, 0.8), labels = c("0", "40", "80")) + 
  labs(x = "Stem abundance", y = NULL, fill = NULL) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = −0.144 ± 0.029"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression("Adj. "*italic(R)^2*" = 0.88"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.87), y = ggpp::as_npc(0.63)), label = "Counts", size = (8*0.35), family = "serif", fontface = "bold") + 
  geom_text(aes(x = ggpp::as_npc(0.84), y = ggpp::as_npc(0.54)), label = "High", size = (8*0.35), family = "serif", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.84), y = ggpp::as_npc(0.36)), label = "Low", size = (8*0.35), family = "serif", hjust = "left") + 
  Sylvan + 
  theme(legend.position = c(0.8, 0.45), 
        legend.text = element_blank(), 
        legend.ticks = element_blank(), 
        legend.background = element_blank(), 
        legend.key.height = unit(0.2, "cm"), 
        legend.key.width = unit(0.2, "cm")); p3

# __2.4 Fig 2D -------------------------------------------------------------------------------------
data <- read.xlsx("save/part1_indi_data.xlsx")
data <- data |> filter(fix_name == "bin_stemmulti-stemmed") |> mutate(n = 1:n()%%3) |> filter(n == 0) |> select(fix_estimate, fix_se) |> 
  mutate(DR = c("damage_1", "damage_2", "damage_3", "damage_4", "damage_5")) |> filter(DR != "damage_1") |> 
  mutate(CI_max = fix_estimate + fix_se*1.96, CI_min = fix_estimate - fix_se*1.96) |> 
  mutate(SE_max = fix_estimate + fix_se, SE_min = fix_estimate - fix_se); data

p4 <- ggplot(data, aes(x = fix_estimate, y = desc(DR))) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -0.7, ymax = -2.3), fill = "#d62728", alpha = 0.02) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -4.3, ymax = -2.7), fill = "#2ca02c", alpha = 0.02) + 
  geom_errorbarh(aes(xmax = CI_max, xmin = CI_min, color = DR), height = 0, linewidth = 0.8, alpha = 0.3) + 
  geom_errorbarh(aes(xmax = SE_max, xmin = SE_min, color = DR), height = 0, linewidth = 1.5, alpha = 0.6) + 
  geom_point(aes(color = DR), shape = c(21, 21, 19, 19), fill = "#ffffff", size = 2.5, alpha = 1) + 
  geom_vline(aes(xintercept = 0), color = "#808080", linetype = 5, linewidth = 0.4) + 
  scale_x_continuous(limits = c(-0.55, 0.28), expand = c(0, 0), breaks = c(-0.4, -0.2, 0), labels = c("−0.4", "−0.2", "0")) + 
  scale_y_continuous(limits = c(-0.7, -4.3)) + 
  scale_color_manual(values = c("#d62728", "#ff7f0e", "#1f77b4", "#2ca02c")) + 
  labs(x = "", y = "") + 
  Sylvan + 
  theme(legend.position = "none", 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 7, r = 2, "pt"), 
        panel.border = element_blank(), 
        axis.line.x = element_line(color = "#000000")); p4

# __2.5 Fig 2E -------------------------------------------------------------------------------------
load(file = "save/part1_spec_list.rdata")
data <- bind_rows(parameters::model_parameters(model_list[[4]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_2"), 
  parameters::model_parameters(model_list[[6]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_3"), 
  parameters::model_parameters(model_list[[8]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_4"), 
  parameters::model_parameters(model_list[[10]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_5")) |> 
  select(DR, Coefficient:SE, CI_low:CI_high) |> set_names(c("DR", "fix_estimate", "fix_se", "CI_min", "CI_max")) |> 
  mutate(SE_min = fix_estimate - fix_se, SE_max = fix_estimate + fix_se); data

p5 <- ggplot(data, aes(x = fix_estimate, y = desc(DR))) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -0.7, ymax = -2.3), fill = "#d62728", alpha = 0.02) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -4.3, ymax = -2.7), fill = "#2ca02c", alpha = 0.02) + 
  geom_errorbarh(aes(xmax = CI_max, xmin = CI_min, color = DR), height = 0, linewidth = 0.8, alpha = 0.3) + 
  geom_errorbarh(aes(xmax = SE_max, xmin = SE_min, color = DR), height = 0, linewidth = 1.5, alpha = 0.6) + 
  geom_point(aes(color = DR), shape = c(19, 19, 19, 19), fill = "#ffffff", size = 2.5, alpha = 1) + 
  geom_vline(aes(xintercept = 0), color = "#808080", linetype = 5, linewidth = 0.4) + 
  scale_x_continuous(limits = c(-1.4, 0.2), expand = c(0, 0), breaks = c(-1, -0.5, 0), labels = c("−1", "−0.5", "0")) + 
  scale_y_continuous(limits = c(-0.7, -4.3)) + 
  scale_color_manual(values = c("#d62728", "#ff7f0e", "#1f77b4", "#2ca02c")) + 
  labs(x = "Standardized coefficients", y = "") + 
  Sylvan + 
  theme(legend.position = "none", 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 7, r = 2, "pt"), 
        panel.border = element_blank(), 
        axis.line.x = element_line(color = "#000000")); p5

# __2.6 Fig 2F -------------------------------------------------------------------------------------
load(file = "save/part1_comm_list.rdata")
data <- bind_rows(parameters::model_parameters(model_list[[6]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_2"), 
  parameters::model_parameters(model_list[[9]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_3"), 
  parameters::model_parameters(model_list[[12]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_4"), 
  parameters::model_parameters(model_list[[15]], standardize = "refit") |> tibble() |> filter(Parameter == "avg_stem") |> mutate(DR = "damage_5")) |> 
  select(DR, Coefficient:SE, CI_low:CI_high) |> set_names(c("DR", "fix_estimate", "fix_se", "CI_min", "CI_max")) |> 
  mutate(SE_min = fix_estimate - fix_se, SE_max = fix_estimate + fix_se); data

p6 <- ggplot(data, aes(x = fix_estimate, y = desc(DR))) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -0.7, ymax = -2.3), fill = "#d62728", alpha = 0.02) + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = ggpp::as_npc(1), ymin = -4.3, ymax = -2.7), fill = "#2ca02c", alpha = 0.02) + 
  geom_errorbarh(aes(xmax = CI_max, xmin = CI_min, color = DR), height = 0, linewidth = 0.8, alpha = 0.3) + 
  geom_errorbarh(aes(xmax = SE_max, xmin = SE_min, color = DR), height = 0, linewidth = 1.5, alpha = 0.6) + 
  geom_point(aes(color = DR), shape = c(21, 21, 19, 19), fill = "#ffffff", size = 2.5, alpha = 1) + 
  geom_vline(aes(xintercept = 0), color = "#808080", linetype = 5, linewidth = 0.4) + 
  scale_x_continuous(limits = c(-0.30, 0.10), expand = c(0, 0), breaks = c(-0.2, -0.1, 0), labels = c("−0.2", "−0.1", "0")) + 
  scale_y_continuous(limits = c(-0.7, -4.3)) + 
  scale_color_manual(values = c("#d62728", "#ff7f0e", "#1f77b4", "#2ca02c")) + 
  labs(x = "", y = "") + 
  Sylvan + 
  theme(legend.position = "none", 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 7, r = 2, "pt"), 
        panel.border = element_blank(), 
        axis.line.x = element_line(color = "#000000")); p6

# __2.7 puzzling -----------------------------------------------------------------------------------
p7 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Individual level", size = (10*0.35), family = "serif", fontface = "bold"); p7

p8 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Species level", size = (10*0.35), family = "serif", fontface = "bold"); p8

p9 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Community level", size = (10*0.35), family = "serif", fontface = "bold"); p9

p1 <- plot_grid(p7, p8, p9, p1, p2, p3, nrow = 2, rel_heights = c(0.4, 5)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.014), y = ggpp::as_npc(0.97), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.349), y = ggpp::as_npc(0.97), label = "(b)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.684), y = ggpp::as_npc(0.97), label = "(c)", size = (10*0.35), family = "serif"); p1

p7 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        panel.background = element_rect(fill = "#ffffff"), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 2.5, label = "Total damage ratio (%)", size = (10*0.35), family = "serif", angle = 90); p7

p1 <- plot_grid(p7, p1, nrow = 1, rel_widths = c(0.4, 15)); p1

p7 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 12)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 0, b = 0, l = 0), 
        panel.grid = element_blank(), 
        panel.background = element_rect(fill = "#ffffff")) + 
  
  geom_rect(aes(xmin = 0.2, xmax = 1.8, ymin = 0.81, ymax = 0.71), fill = "#d62728", alpha = 0.2) + 
  geom_rect(aes(xmin = 0.6, xmax = 1.4, ymin = 0.86, ymax = 0.66), fill = "#d62728", alpha = 0.6) + 
  geom_point(aes(x = 1, y = 0.76), color = "#d62728", fill = "#ffffff", shape = 19, size = 2.5) + 
  annotate(geom = "text", x = 1, y = 0.3, label = "Uprooting", size = (9*0.35), family = "serif") + 

  geom_rect(aes(xmin = 2.2, xmax = 3.8, ymin = 0.81, ymax = 0.71), fill = "#ff7f0e", alpha = 0.2) + 
  geom_rect(aes(xmin = 2.6, xmax = 3.4, ymin = 0.86, ymax = 0.66), fill = "#ff7f0e", alpha = 0.6) + 
  geom_point(aes(x = 3, y = 0.76), color = "#ff7f0e", fill = "#ffffff", shape = 19, size = 2.5) + 
  annotate(geom = "text", x = 3, y = 0.3, label = "Clear-bole broken", size = (9*0.35), family = "serif") + 

  geom_rect(aes(xmin = 4.2, xmax = 5.8, ymin = 0.81, ymax = 0.71), fill = "#1f77b4", alpha = 0.2) + 
  geom_rect(aes(xmin = 4.6, xmax = 5.4, ymin = 0.86, ymax = 0.66), fill = "#1f77b4", alpha = 0.6) + 
  geom_point(aes(x = 5, y = 0.76), color = "#1f77b4", fill = "#ffffff", shape = 19, size = 2.5) + 
  annotate(geom = "text", x = 5, y = 0.3, label = "Crown broken", size = (9*0.35), family = "serif") + 
  
  geom_rect(aes(xmin = 6.2, xmax = 7.8, ymin = 0.81, ymax = 0.71), fill = "#2ca02c", alpha = 0.2) + 
  geom_rect(aes(xmin = 6.6, xmax = 7.4, ymin = 0.86, ymax = 0.66), fill = "#2ca02c", alpha = 0.6) + 
  geom_point(aes(x = 7, y = 0.76), color = "#2ca02c", fill = "#ffffff", shape = 19, size = 2.5) + 
  annotate(geom = "text", x = 7, y = 0.3, label = "Branch broken", size = (9*0.35), family = "serif") + 

  geom_rect(aes(xmin = 9.5, xmax = 11, ymin = 0.70, ymax = 0.80), fill = "#d62728", alpha = 0.2) + 
  annotate(geom = "text", x = 11.15, y = 0.75, label = "95% CI", size = (9*0.35), family = "serif", hjust = "left") + 
  geom_rect(aes(xmin = 9.9, xmax = 10.6, ymin = 0.10, ymax = 0.40), fill = "#d62728", alpha = 0.6) + 
  annotate(geom = "text", x = 11.15, y = 0.25, label = "± SE", size = (9*0.35), family = "serif", hjust = "left") + 

  geom_point(aes(x = 8.15, 0.75), color = "#d62728", fill = "#ffffff", shape = 21, size = 2.5) + 
  annotate(geom = "text", x = 8.3, y = 0.75, label = expression(italic(P)*" ≥ 0.05"), size = (9*0.35), family = "serif", hjust = "left") + 
  geom_point(aes(x = 8.15, 0.25), color = "#d62728", fill = "#ffffff", shape = 19, size = 2.5) + 
  annotate(geom = "text", x = 8.3, y = 0.25, label = expression(italic(P)*" < 0.05"), size = (9*0.35), family = "serif", hjust = "left"); p7

p2 <- plot_grid(plot_grid(p4, p5, p6, nrow = 1), p7, nrow = 2, rel_heights = c(5, 0.8)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.014), y = ggpp::as_npc(0.97), label = "(d)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.349), y = ggpp::as_npc(0.97), label = "(e)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.684), y = ggpp::as_npc(0.97), label = "(f)", size = (10*0.35), family = "serif"); p2

p7 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        panel.background = element_rect(fill = "#ffffff"), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 2.5, label = "Category-specific damage", size = (10*0.35), family = "serif", angle = 90); p7

plot_grid(p1, plot_grid(p7, p2, rel_widths = c(0.4, 15)), nrow = 2, align = "hv", rel_heights = c(5.4, 4.6))
ggsave(file = "save/fig_2.tiff", width = 16, height = 10, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_anal, data_comm, data_indi, data_spec, model, model_list, p1, p2, p3, p4, p5, p6, p7, p8, p9)

# 03. figure 3 -------------------------------------------------------------------------------------
load(file = "data/data_PCA.rdata")
load(file = "data/data_mult.rdata")

# __3.1 Fig 3A -------------------------------------------------------------------------------------
p1 <- ggplot() + 
  geom_hex(data = data_PCA[[2]]$ind$coord, aes(x = Dim.1, y = Dim.2), bins = 20, linewidth = 0.3) + 
  scale_fill_gradientn(colors = c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")) + 
  geom_vline(xintercept = 0, linetype = 5, , linewidth = 0.4) + 
  geom_hline(yintercept = 0, linetype = 5, , linewidth = 0.4) + 
  geom_segment(data = bind_cols(data_PCA[[2]]$var$coord), aes(x = 0, y = 0, xend = Dim.1*6, yend = Dim.2*6, color = Dim.1*Dim.1 + Dim.2*Dim.2), 
    arrow = arrow(angle = 15, length = unit(0.075, "inches"), type = "closed"), linewidth = 0.6) + 
  scale_color_gradientn(colors = c("#E7B800", "#FC4E07")) + 
  labs(x = "Trait PC1 (59.23%)", y = "Trait PC2 (14.47%)", title = NULL, fill = NULL, color = NULL) + 
  annotate(geom = "text", x = -5.40, y = -0.70, label = "SLA", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  0.60, y =  6.00, label = "LeafN", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.90, y =  0.50, label = "SM", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  6.00, y = -0.30, label = "SL", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.70, y = -0.80, label = "SW", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  4.50, y = -3.00, label = "DM", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.30, y =  2.80, label = "Hmax", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.82, y =  1.20, label = "RDmax", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.10, y = -1.40, label = "WD", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  2.30, y = -1.00, label = "P50", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.21)), label = "Counts", size = (10*0.35), family = "serif", fontface = "bold", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.11)), label = "Contribution", size = (10*0.35), family = "serif", fontface = "bold", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.95), y = ggpp::as_npc(0.04)), label = "High", size = (8*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.04)), label = "Low", size = (8*0.35), family = "serif", hjust = "left") + 
  scale_x_continuous(limits = c(-6, 6), breaks = c(-6, 0, 6), labels = c("−6", "0", "6")) + 
  scale_y_continuous(limits = c(-6, 6), breaks = c(-6, 0, 6), labels = c("−6", "0", "6")) + 
  Sylvan + 
  theme(legend.position = c(0.8, 0.12), 
        legend.text = element_blank(), 
        legend.ticks = element_blank(), 
        legend.background = element_blank(), 
        legend.key.height = unit(0.25, "cm"), 
        legend.key.width = unit(0.6, "cm"), 
        legend.direction = "horizontal"); p1

# __3.2 Fig 3B -------------------------------------------------------------------------------------
p2 <- data_PCA[[2]]$var$contrib |> as_tibble(rownames = "names") |> 
  mutate(names = factor(names, levels = c("F_P50", "F_WD", "F_RDmax", "F_Hmax", "F_DA", "F_SW", "F_SL", "F_SM", "F_LeafN", "F_SLA"), 
    labels = c("P50", "WD", "RDmax", "Hmax", "DM", "SW", "SL", "SM", "LeafN", "SLA"))) |> 
  ggplot(aes(x = names, y = Dim.1)) + 
  geom_col(fill = "#70a7ad", width = 0.5) + 
  geom_hline(aes(yintercept = 0)) + 
  coord_flip() + 
  labs(x = NULL, y = "Contribution (%)", title = "PC1") + 
  Sylvan + 
  theme(panel.border = element_blank(), 
        plot.title = element_text(hjust = 0.5, face = "plain"), 
        axis.line.x = element_line(color = "#000000", size = 0.5)); p2

# __3.3 Fig 3C -------------------------------------------------------------------------------------
p3 <- data_PCA[[2]]$var$contrib |> as_tibble(rownames = "names") |> 
  mutate(names = factor(names, levels = c("F_P50", "F_WD", "F_RDmax", "F_Hmax", "F_DA", "F_SW", "F_SL", "F_SM", "F_LeafN", "F_SLA"), 
    labels = c("P50", "WD", "RDmax", "Hmax", "DM", "SW", "SL", "SM", "LeafN", "SLA"))) |> 
  ggplot(aes(x = names, y = Dim.2)) + 
  geom_col(fill = "#70a7ad", width = 0.5) + 
  geom_hline(aes(yintercept = 0)) + 
  coord_flip() + 
  labs(x = NULL, y = "Contribution (%)", title = "PC2") + 
  Sylvan + 
  theme(panel.border = element_blank(), 
        plot.title = element_text(hjust = 0.5, face = "plain"), 
        axis.line.x = element_line(color = "#000000", size = 0.5)); p3

# __3.4 Fig 3D -------------------------------------------------------------------------------------
model <- gam(n_stem ~ F_Trait_PC1 + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_mult, method = "REML")
summary(model); r2(model); data_mult |> summarise(min = min(F_Trait_PC1), max = max(F_Trait_PC1))
data <- data.frame(F_Trait_PC1 = seq(-4.5, 6.5, 0.001), E = mean(data_mult$E), N = mean(data_mult$N), site = "x1", site_plot = "x1_A")
pred <- predict(model, data, type = "response", se.fit = TRUE)
data$fit <- pred$fit
data$se <- pred$se.fit
data$lower <- pred$fit - 1.96*pred$se.fit
data$upper <- pred$fit + 1.96*pred$se.fit

p4 <- ggplot() + 
  geom_point(data = data_mult, aes(x = F_Trait_PC1, y = n_stem), color = "#bfbfbf", shape = 16, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = F_Trait_PC1, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = F_Trait_PC1, y = fit), color = "#aa71a4") + 
  scale_x_continuous(limits = c(-4.5, 6.5), breaks = c(-4.5, 6.5), labels = c("−4.5", "6.5")) + 
  scale_y_continuous(limits = c(0.92, 2.6), breaks = c(1, 1.7, 2.4)) + 
  labs(x = "Trait PC1", y = "Stem abundance") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.90)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  Sylvan; p4

# __3.5 Fig 3E -------------------------------------------------------------------------------------
model <- gam(n_stem ~ F_Trait_PC2 + te(E, N) + s(site, bs = "re"), data = data_mult, method = "REML")
summary(model); r2(model); data_mult |> summarise(min = min(F_Trait_PC2), max = max(F_Trait_PC2))
data <- data.frame(F_Trait_PC2 = seq(-3.5, 5.5, 0.001), E = mean(data_mult$E), N = mean(data_mult$N), site = "h16", site_plot = "h16_A")
pred <- predict(model, data, type = "response", se.fit = TRUE)
data$fit <- pred$fit
data$se <- pred$se.fit
data$lower <- pred$fit - 1.96*pred$se.fit
data$upper <- pred$fit + 1.96*pred$se.fit

p5 <- ggplot() + 
  geom_point(data = data_mult, aes(x = F_Trait_PC2, y = n_stem), color = "#bfbfbf", shape = 16, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = F_Trait_PC2, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = F_Trait_PC2, y = fit), color = "#aa71a4", linetype = 5) + 
  scale_x_continuous(limits = c(-3.5, 5.5), breaks = c(-3.5, 5.5), labels = c("−3.5", "5.5")) + 
  scale_y_continuous(limits = c(0.92, 2.6), breaks = c(1, 1.7, 2.4)) + 
  labs(x = "Trait PC2", y = "Stem abundance") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.90)), label = expression(italic(P)*" = 0.352      "), size = (9*0.35), family = "serif", hjust = "right") + 
  Sylvan; p5

# __3.6 puzzling -----------------------------------------------------------------------------------
plot_grid(
  plot_grid(p1, plot_grid(p2, p3, nrow = 2), nrow = 1, rel_widths = c(2, 1)), 
  plot_grid(p4, p5, nrow = 1), nrow = 2, rel_heights = c(8, 4)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.02), y = ggpp::as_npc(0.980), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.68), y = ggpp::as_npc(0.980), label = "(b)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.68), y = ggpp::as_npc(0.650), label = "(c)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.02), y = ggpp::as_npc(0.318), label = "(d)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.52), y = ggpp::as_npc(0.318), label = "(e)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_3.tiff", width = 16, height = 16, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_anal, data_mult, data_PCA, model, p1, p2, p3, p4, p5, pred)

# 04. figure 4 -------------------------------------------------------------------------------------
load(file = "save/part2_MuMIn_data.rdata")
data <- data_coef |> filter(type == "imputed_subset") |> mutate(Var2 = c("", "Trait PC1", "Basal area", "Tree height", "Forest stand", "Elevation"))

# __4.1 Fig 4A -------------------------------------------------------------------------------------
p1 <- ggplot(data, aes(x = 1, y = ratio)) + 
  geom_col(aes(fill = Var)) + 
  geom_text(aes(x = 1, y = cum_ratio, label = Var2), size = (10*0.35), family = "serif") + 
  geom_hline(data = mutate(data, n = cumsum(ratio)) |> filter(n != 1), aes(yintercept = n), color = "#bfbfbf", linewidth = 0.3) + 
  scale_x_continuous(expand = c(0, 0)) + 
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) + 
  scale_fill_manual(values = c("#66CCFF", "#4DA6D9", "#45C945", "#B3E67F", "#80C0A0", "#9575CD", "#9999CC")) + 
  labs(y = "Relative effect of estimates (%)", fill = NULL) + 
  theme_minimal(base_family = "serif") + 
  theme(plot.background = element_rect(fill = "#ffffff", color = "#ffffff"), 
        axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9, colour = "#000000"), 
        axis.text.x = element_blank(), 
        axis.title.x = element_blank(), 
        axis.line.y = element_line(), 
        axis.ticks.y = element_line(), 
        panel.grid = element_blank(), 
        legend.position = "none"); p1

# __4.2 Fig 4B -------------------------------------------------------------------------------------
p2 <- ggplot(data, aes(x = Estimate, y = desc(Var))) + 
  geom_vline(aes(xintercept = 0), alpha = 0.4) + 
  geom_errorbarh(aes(xmax = Estimate + 1.96 * SE, xmin = Estimate - 1.96 * SE, color = Var), height = 0, linewidth = 1.2, alpha = 0.4) + 
  geom_errorbarh(aes(xmax = Estimate + SE, xmin = Estimate - SE, color = Var), height = 0, linewidth = 2.4, alpha = 0.6) + 
  geom_point(aes(color = Var), shape = c(21, 19, 19, 19, 19, 19), fill = "#ffffff", size = 4, alpha = 1) + 
  geom_text(aes(x = Estimate + 1.96 * SE, y = desc(Var) + 0.05, label = Symbol), size = (10*0.35), family = "serif", hjust = "right") + 
  geom_rect(aes(xmin = 0.24, xmax = 0.52, ymin = -6.0, ymax = -4.4), fill = "#66ccff", alpha = 0.01) + 
  geom_point(aes(x = 0.30, -4.6), color = "#9575cd", fill = "#ffffff", shape = 21, size = 4) + 
  annotate(geom = "text", x = 0.35, y = -4.6, label = expression(italic(P)*" ≥ 0.05"), size = (9*0.35), family = "serif", hjust = "left") + 
  geom_point(aes(x = 0.30, -4.9), color = "#9575cd", fill = "#ffffff", shape = 19, size = 4) + 
  annotate(geom = "text", x = 0.35, y = -4.9, label = expression(italic(P)*" < 0.05"), size = (9*0.35), family = "serif", hjust = "left") + 
  geom_errorbarh(aes(xmax = 0.28, xmin = 0.48, y = -5.2), color = "#d5c8eb", height = 0, linewidth = 1.2) + 
  annotate(geom = "text", x = 0.38, y = -5.4, label = "95% CI", size = (9*0.35), family = "serif") + 
  geom_errorbarh(aes(xmax = 0.33, xmin = 0.43, y = -5.7), color = "#bface1", height = 0, linewidth = 2.4) + 
  annotate(geom = "text", x = 0.38, y = -5.9, label = "± SE", size = (9*0.35), family = "serif") + 
  scale_x_continuous(limits = c(-0.38, 0.54), expand = c(0, 0), breaks = c(-0.3, 0, 0.3), labels = c("−0.3", "0", "0.3")) + 
  scale_color_manual(values = c("#66CCFF", "#4DA6D9", "#45C945", "#B3E67F", "#80C0A0", "#9575CD", "#9999CC")) + 
  theme_bw(base_family = "serif") + 
  labs(x = "Parameter estimates", y = NULL) + 
  theme(panel.grid.major.x = element_blank(), 
        panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9, colour = "#000000"), 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank(), 
        axis.ticks = element_line(colour = "#000000", linewidth = 0.3), 
        panel.border = element_rect(fill = NA, colour = "#000000", linewidth = 0.8), 
        legend.position = "none"); p2

# __4.3 puzzling -----------------------------------------------------------------------------------
p3 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 2.5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.92, y = 0.5, label = expression("Adj. "*italic(R)^2*" = 0.76"), size = (10*0.35), family = "serif", fontface = "bold", hjust = "left"); p3

p4 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 7.3)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 0.5, label = expression("Moran’s index = −0.029, "*italic(P)*" = 0.962"), size = (10*0.35), family = "serif", fontface = "bold", hjust = "left"); p4

plot_grid(
  plot_grid(p3, NULL, p4, nrow = 1, align = "h", axis = "b", rel_widths = c(2.5, 0.2, 7.3)), 
  plot_grid(p1, NULL, p2, nrow = 1, align = "h", axis = "b", rel_widths = c(2.5, 0.2, 7.3)), 
  nrow =2, rel_heights = c(0.5, 13.5)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.985), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.270), y = ggpp::as_npc(0.985), label = "(b)", size = (10*0.35), family = "serif") + 
  geom_segment(aes(x = ggpp::as_npc(0.17), y = ggpp::as_npc(0.081), xend = ggpp::as_npc(0.17), yend = ggpp::as_npc(0.042)), 
    arrow = arrow(angle = 15, length = unit(0.14, "cm"), type = "closed"), linewidth = 0.5) + 
  annotate(geom = "text", x = ggpp::as_npc(0.17), y = ggpp::as_npc(0.03), label = "Trait PC2", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_4.tiff", width = 14, height = 14, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_coef, p1, p2, p3, p4)

# 05. figure 5 -------------------------------------------------------------------------------------
# __5.1 Fig 5A -------------------------------------------------------------------------------------
# use PPT for drawing --

# __5.2 Fig 5B -------------------------------------------------------------------------------------
load(file = "save/part3_SEM_list.rdata")
model_sem <- model_list[[2]]

data_effect <- data.frame(Response = c("DR", "DR", "DR", "DR", "DR", "DR", "DR", "stem", "stem", "stem", "stem", "stem", "stem", "H", "H", "H", "H", "BA", "BA", "BA", "BA"), 
  Predictor = c("alti2", "stan", "PC1", "PC2", "H", "BA", "stem", "alti1", "stan", "PC1", "PC2", "H", "BA", "alti1", "stan", "PC1", "PC2", "alti1", "stan", "PC1", "PC2"), 
  ID = c(1:21)) |> left_join(model_sem$coefficients[, c(1:3, 7)] |> filter(!str_detect(Predictor, "s\\("))) |> mutate(Estimate = ifelse(is.na(P.Value), 0, Estimate)) |> 
  mutate(Estimate = as.numeric(Estimate)) |> mutate(Direct = ifelse(Response == "DR", Estimate, NA)) |> 
  mutate(Indirect = ifelse(ID == 1, cur_data()[ 8, 4]*cur_data()[ 7, 4] + cur_data()[14, 4]*cur_data()[ 5, 4] + cur_data()[14, 4]*cur_data()[12, 4]*cur_data()[ 7, 4] + cur_data()[18, 4]*cur_data()[ 6, 4] + cur_data()[18, 4]*cur_data()[13, 4]*cur_data()[ 7, 4], NA)) |> 
  mutate(Indirect = ifelse(ID == 2, cur_data()[ 9, 4]*cur_data()[ 7, 4] + cur_data()[15, 4]*cur_data()[ 5, 4] + cur_data()[15, 4]*cur_data()[12, 4]*cur_data()[ 7, 4] + cur_data()[19, 4]*cur_data()[ 6, 4] + cur_data()[19, 4]*cur_data()[13, 4]*cur_data()[ 7, 4], Indirect)) |> 
  mutate(Indirect = ifelse(ID == 3, cur_data()[10, 4]*cur_data()[ 7, 4] + cur_data()[16, 4]*cur_data()[ 5, 4] + cur_data()[16, 4]*cur_data()[12, 4]*cur_data()[ 7, 4] + cur_data()[20, 4]*cur_data()[ 6, 4] + cur_data()[20, 4]*cur_data()[13, 4]*cur_data()[ 7, 4], Indirect)) |> 
  mutate(Indirect = ifelse(ID == 4, cur_data()[11, 4]*cur_data()[ 7, 4] + cur_data()[17, 4]*cur_data()[ 5, 4] + cur_data()[17, 4]*cur_data()[12, 4]*cur_data()[ 7, 4] + cur_data()[21, 4]*cur_data()[ 6, 4] + cur_data()[21, 4]*cur_data()[13, 4]*cur_data()[ 7, 4], Indirect)) |> 
  mutate(Indirect = ifelse(ID == 5, cur_data()[12, 4]*cur_data()[ 7, 4], Indirect)) |> 
  mutate(Indirect = ifelse(ID == 6, cur_data()[13, 4]*cur_data()[ 7, 4], Indirect)) |> 
  mutate(Indirect = ifelse(ID == 7, 0, Indirect)) |> 
  filter(!is.na(Direct)) |> select(!ID) |> mutate(Indirect = as.numeric(Indirect), Total = Direct + Indirect) |> tibble()

data_effect |> pivot_longer(cols = Direct:Total, names_to = "trait", values_to = "value") |> 
  mutate(Predictor = factor(Predictor, levels = c("alti2", "stan", "PC1", "PC2", "H", "BA", "stem"), labels = c("Elevation", "Forest stand", "Trait PC1", "Trait PC2", "Tree height", "Basal area", "Stem abundance"))) |> 
  ggplot(aes(x = Predictor, y = value, fill = trait)) + 
  geom_col(position = "dodge", width = 0.64) + 
  geom_hline(yintercept = 0, linewidth = 0.2) + 
  labs(x = NULL, y = "Standardized effects", fill = NULL) + 
  scale_fill_manual(values = c("#6cb509", "#609bef", "#a47bc2"), labels = c("Direct effects", "Indirect effects", "Total effects")) + 
  scale_y_continuous(limits = c(-0.45, 0.45), breaks = c(-0.4, 0, 0.4), labels = c("−0.4", "0", "0.4")) + 
  Sylvan + 
  theme(legend.position = c(0.89, 0.13), 
        legend.background = element_blank(), 
        legend.key.size = unit(0.25, "cm"), 
        legend.text = element_text(size = 9), 
        axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9, color = "#000000"), 
        axis.ticks = element_line(color = "#000000"), 
        axis.text.x = element_text(angle = 10), 
        plot.margin = margin(t = 2, b = -4, l = 2, r = 2, "pt"))

ggsave(file = "save/fig_5.tiff", width = 13.6, height = 4.8, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data_effect, model_list, model_sem)

# 06. figure S1 ------------------------------------------------------------------------------------
load(file = "data/data_else.rdata")

data <- data_else[[4]] |> mutate(across(T:P, ~ as.numeric(.))) |> drop_na() |> filter(month == 3) |> arrange(P) |> mutate(ID = 1:n())
quantile(data$T, probs = c(0.025, 0.975))
quantile(data$P, probs = c(0.025, 0.975))
quantile(data$ID, probs = c(0.025, 0.975))

p1 <- ggplot() + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = -0.4, ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.2) + 
  geom_rect(aes(xmin = -0.4, xmax = 15.3, ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.4) + 
  geom_rect(aes(xmin = 15.3, xmax = ggpp::as_npc(1), ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.2) + 
  geom_density(data = data , aes(x = T), color = "#5b0000", fill = "#87ceeb", alpha = 0.5) + 
  geom_segment(aes(x = -0.4, y = ggpp::as_npc(0), xend = -0.4, yend = ggpp::as_npc(1)), color = "#f48a02") + 
  geom_segment(aes(x = 15.3, y = ggpp::as_npc(0), xend = 15.3, yend = ggpp::as_npc(1)), color = "#f48a02") + 
  geom_text(aes(x = ggpp::as_npc(0.1), y = ggpp::as_npc(0.95)), label = "2.5%", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = ggpp::as_npc(0.5), y = ggpp::as_npc(0.95)), label = "95%", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = ggpp::as_npc(0.9), y = ggpp::as_npc(0.95)), label = "2.5%", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = -4.2, y = 0.012), label = "Ice storm", size = (9*0.35), family = "serif") + 
  geom_point(aes(x = -2.2, y = 0.006), size = 3, shape = 16, color = "#a1625d") + 
  scale_x_continuous(expand = c(0, 0), limits = c(-8, 23.5), breaks = c(0, 10, 20)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 0.105), breaks = c(0, 0.05, 0.1)) + 
  labs(x = "Daily mean temperatrue [℃]", y = "Density") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p1

p2 <- ggplot() + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = 1481.05, ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.4) + 
  geom_rect(aes(xmin = 1481.05, xmax = ggpp::as_npc(1), ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.2) + 
  geom_line(data = data, aes(x = ID, y = P), color = "#5b0000") + 
  geom_segment(aes(x = 1481.05, y = ggpp::as_npc(0), xend = 1481.05, yend = ggpp::as_npc(1)), color = "#f48a02") + 
  geom_text(aes(x = ggpp::as_npc(0.5), y = ggpp::as_npc(0.95)), label = "97.5%", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = ggpp::as_npc(0.9), y = ggpp::as_npc(0.95)), label = "        2.5%", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = 1530, y = 38), label = "Ice storm", size = (9*0.35), family = "serif", hjust = "left") + 
  geom_point(aes(x = 1518, y = 40.7), size = 3, shape = 16, color = "#a1625d") + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 1800), breaks = c(0, 750, 1500)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(-0.5, 43), breaks = c(0, 20, 40)) + 
  labs(x = "Count", y = "Daily mean precipitation (mm)") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p2

plot_grid(p1, p2, nrow = 2, align = "v") + 
  annotate(geom = "text", x = ggpp::as_npc(0.018), y = ggpp::as_npc(0.98), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.018), y = ggpp::as_npc(0.48), label = "(b)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S1.tiff", width = 12, height = 14.4, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_else, p1, p2)

# 07. figure S2 ------------------------------------------------------------------------------------
load(file = "data/data_indi.rdata")

data_indi |> summarise(mean = mean(n_stem), sd = sd(n_stem), tail = sd/mean)
data_indi |> filter(n_stem == 1) |> count() |> mutate(ratio = n/(37596)) |> as.data.frame()
p1 <- ggplot() + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = 1.5, ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.4) + 
  geom_rect(aes(xmin = 1.5, xmax = ggpp::as_npc(1), ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.2) + 
  geom_col(data = group_by(data_indi, n_stem) |> mutate(n = sum(n_stem)) |> count(n), aes(x = n_stem, y = n), width = 0.6, color = "#5b0000", fill = "#87ceeb", alpha = 0.5) + 
  geom_segment(aes(x = 1.5, y = ggpp::as_npc(0), xend = 1.5, yend = ggpp::as_npc(1)), color = "#f48a02") + 
  geom_text(aes(x = 2.5, y = ggpp::as_npc(0.95)), label = "Single-stemming", size = (9*0.35), family = "serif", hjust = "left") + 
  geom_text(aes(x = 2.5, y = ggpp::as_npc(0.85)), label = "24,586 [65.40%]", size = (9*0.35), family = "serif", hjust = "left") + 
  geom_text(aes(x = 7.5, y = ggpp::as_npc(0.95)), label = "Multi-stemming", size = (9*0.35), family = "serif", hjust = "left") + 
  geom_text(aes(x = 7.5, y = ggpp::as_npc(0.85)), label = "13,010 [34.60%]", size = (9*0.35), family = "serif", hjust = "left") + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 20), breaks = c(1, 3, 5, 7, 9, 11, 13, 15, 17, 19)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 26000), breaks = c(0, 12000, 24000)) + 
  labs(x = "Stems per tree", y = "Density") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p1

data <- data_indi |> count(species) |> arrange(n) |> mutate(ID = 1:n())
p2 <- ggplot() + 
  geom_rect(aes(xmin = ggpp::as_npc(0), xmax = 105, ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.4) + 
  geom_rect(aes(xmin = 105, xmax = ggpp::as_npc(1), ymin = ggpp::as_npc(0), ymax = ggpp::as_npc(1)), fill = "#7392a6", alpha = 0.2) + 
  geom_line(data = data, aes(x = ID, y = n), color = "#5b0000") + 
  geom_segment(aes(x = 105, y = ggpp::as_npc(0), xend = 105, yend = ggpp::as_npc(1)), color = "#f48a02") + 
  geom_text(aes(x = 52.5, y = ggpp::as_npc(0.9)), label = "Number of trees < 18\n105 species", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = 142.5, y = ggpp::as_npc(0.9)), label = "Number of trees ≥ 18\n75 species", size = (9*0.35), family = "serif") + 
  scale_x_continuous(expand = c(0, 0), limits = c(-9, 190), breaks = c(1, 105, 180)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(-100, 7000), breaks = c(0, 3000, 6000)) + 
  labs(x = "Species ID", y = "Number of trees") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p2; rm(data)

plot_grid(p1, p2, nrow = 2, align = "v") + 
  annotate(geom = "text", x = ggpp::as_npc(0.018), y = ggpp::as_npc(0.98), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.018), y = ggpp::as_npc(0.48), label = "(b)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S2.tiff", width = 12, height = 14.4, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data_indi, p1, p2)

# 08. figure S3 ------------------------------------------------------------------------------------
load(file = "data/data_mult.rdata")

data_set <- data_mult |> select(H:BA, F_Trait_PC1:F_Trait_PC2, altitude:forest_age)
corr <- cor(data_set, use = "pairwise.complete.obs")
pval <- ggcorrplot::cor_pmat(data_set)
ggcorrplot::ggcorrplot(corr, lab = TRUE, p.mat = pval, sig.level = 0.05)

data <- bind_cols(
  as.data.frame(as.table(corr)) |> mutate(cor = Freq) |> 
    mutate(X = factor(Var1, levels = c("H", "BA", "F_Trait_PC1", "F_Trait_PC2", "altitude", "forest_age"), 
      labels = c("Var 1", "Var 2", "Var 3", "Var 4", "Var 5", "Var 6"))) |> 
    mutate(Y = factor(Var2, levels = c("forest_age", "altitude", "F_Trait_PC2", "F_Trait_PC1", "BA", "H"), 
      labels = c("Var 6", "Var 5", "Var 4", "Var 3", "Var 2", "Var 1"))) |> select(X, Y, cor), 
  as.data.frame(as.table(pval)) |> mutate(p = Freq) |> select(p)) |> mutate(cor_chr = as.character(round(cor, 2))) |> mutate(cor_chr = str_replace(cor_chr, "-", "−"))

p1 <- ggplot(data, aes(x = X, y = Y)) + 
  geom_point(aes(color = cor), shape = 15, size = 10, stroke = 0) + 
  geom_text(aes(label = cor_chr), size = (8*0.35)) + 
  scale_color_gradientn(colors = c("#A6CBE6", "#F5E6A3", "#E87A52")) + 
  theme_minimal(base_family = "serif") + 
  theme(axis.text = element_text(size = 9, colour = "#000000"), 
    axis.title = element_blank(), 
    axis.ticks = element_blank(), 
    panel.grid = element_blank(), 
    legend.position = "none", 
    plot.title = element_text(size = 10, face = "bold"),
    plot.margin = margin(t = 0, b = 0, l = 0, r = 0, "pt")); p1

model <- lme4::lmer(n_stem ~ H + BA + F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + (1 | site), data = data_mult)
data <- car::vif(model) |> as.data.frame() |> rownames_to_column() |> set_names("Y", "VIF") |> 
  mutate(Y = factor(Y, levels = c("forest_age", "altitude", "F_Trait_PC2", "F_Trait_PC1", "BA", "H"), labels = c("Var 6", "Var 5", "Var 4", "Var 3", "Var 2", "Var 1")))

p2 <- ggplot(data, aes(x = VIF, y = Y)) + 
  geom_segment(aes(x = 1, y = ggpp::as_npc(0), xend = 1, yend = ggpp::as_npc(1)), color = "#808080", alpha = 0.1, linewidth = 0.4, linetype = 5) + 
  geom_segment(aes(x = 2, y = ggpp::as_npc(0), xend = 2, yend = ggpp::as_npc(1)), color = "#808080", alpha = 0.1, linewidth = 0.4, linetype = 5) + 
  geom_col(fill = "#71c9dd", position = "dodge", width = 0.8, alpha = 0.8) + 
  geom_text(aes(x = VIF + 0.4, label = round(VIF, 2)), size = (8*0.35)) + 
  geom_segment(aes(x = 0, y = ggpp::as_npc(0), xend = 0, yend = ggpp::as_npc(1)), color = "#808080", alpha = 0.1, linewidth = 0.4) + 
  scale_x_continuous(limits = c(0, 2.7), expand = c(0.1, 0), breaks = c(0, 1, 2)) + 
  labs(x = "VIF value", y = NULL) + 
  theme_minimal(base_family = "serif") + 
  theme(axis.text = element_text(size = 9, colour = "#000000"), 
    axis.title = element_text(size = 10), 
    axis.text.y = element_blank(), 
    panel.grid = element_blank(), 
    legend.position = "none", 
    plot.title = element_text(size = 10, face = "bold"),
    plot.margin = margin(t = 0, b = 0, l = 0, r = 0, "pt")); p2

p3 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 12)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.1, y = 0.5, label = "Heatmap of correlation test", size = (10*0.35), family = "serif", fontface = "bold", hjust = "left") + 
  annotate(geom = "text", x = 9.1, y = 0.5, label = "VIF scores",   size = (10*0.35), family = "serif", fontface = "bold", hjust = "left"); p3

p4 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 12)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1.5)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 1.1, label = "Var 1: Tree height",  size = (8*0.35), family = "serif", hjust = "left") + 
  annotate(geom = "text", x = 4.5, y = 1.1, label = "Var 2: Basal area",   size = (8*0.35), family = "serif", hjust = "left") + 
  annotate(geom = "text", x = 8.5, y = 1.1, label = "Var 3: Trait PC1",    size = (8*0.35), family = "serif", hjust = "left") + 
  annotate(geom = "text", x = 0.5, y = 0.4, label = "Var 4: Trait PC2",    size = (8*0.35), family = "serif", hjust = "left") + 
  annotate(geom = "text", x = 4.5, y = 0.4, label = "Var 5: Elevation",    size = (8*0.35), family = "serif", hjust = "left") + 
  annotate(geom = "text", x = 8.5, y = 0.4, label = "Var 6: Forest stand", size = (8*0.35), family = "serif", hjust = "left"); p4

plot_grid(p3, (p1 + p2 + plot_layout(ncol = 2, widths = c(6.5, 2.5))), p4, nrow = 3, rel_heights = c(0.3, 6.7, 1)) + 
  geom_segment(aes(x = ggpp::as_npc(0.01), y = ggpp::as_npc(0.13), xend = ggpp::as_npc(0.99), yend = ggpp::as_npc(0.13)), color = "#808080", linetype = 5, alpha = 0.5, linewidth = 0.4)
ggsave(file = "save/fig_S3.tiff", width = 9, height = 8, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(corr, data, data_mult, data_set, pval, model, p1, p2, p3, p4)

# 09. figure S4 ------------------------------------------------------------------------------------
# use PPT for drawing --

# 10. figure S5 ------------------------------------------------------------------------------------
load(file = "data/data_indi.rdata")
load(file = "save/part1_indi_list.rdata")
data_anal <- data_indi

model_resid <- recalculateResiduals(simulateResiduals(model_list[[1]]), group = data_anal$quadrat)
data_coord <- model_resid$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)

p1 <- data_anal |> mutate(resid = residuals(simulateResiduals(model_list[[1]]))) |> 
  ggplot(aes(x = E, y = N, color = resid)) + 
  geom_point(size = 2) + 
  scale_color_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0.5) + 
  labs(title = "Spatial distribution of simulative residuals with GLMM", color = "Residuals", x = "E [Km]", y = "N [Km]") + 
  annotate(geom = "text", x = 12, y = 30, label = expression("Moran’s index = 0.213, "*italic(P)*" < 0.001"), size = (12*0.35), family = "serif", fontface = "bold") + 
  theme_minimal(base_family = "serif") + 
  theme(legend.position = c(0.9, 0.24)); p1

model_resid <- recalculateResiduals(simulateResiduals(model_list[[3]]), group = data_anal$quadrat)
data_coord <- model_resid$group |> tibble() |> distinct() |> set_names("quadrat") |> left_join(data_anal |> select(quadrat, E:N) |> distinct())
testSpatialAutocorrelation(model_resid, x = data_coord$E, y = data_coord$N, plot = FALSE, alternative = "greater"); rm(data_coord)

p2 <- data_anal |> mutate(resid = residuals(simulateResiduals(model_list[[3]]))) |> 
  ggplot(aes(x = E, y = N, color = resid)) + 
  geom_point(size = 2) + 
  scale_color_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0.5) + 
  labs(title = "Spatial distribution of simulative residuals with GAMM", color = "Residuals", x = "E [Km]", y = "N [Km]") + 
  annotate(geom = "text", x = 12, y = 30, label = expression("Moran’s index = −0.033, "*italic(P)*" = 0.980"), size = (12*0.35), family = "serif", fontface = "bold") + 
  theme_minimal(base_family = "serif") + 
  theme(legend.position = c(0.9, 0.24)); p2

tiff("save/vis_gam_indi_01.png", width = 10, height = 8, units = "in", res = 300)
par(family = "serif", cex = 1)
vis.gam(model_list[[3]], view = c("bin_stem", "E"), theta = 130, color = "bw", xlab = "\n\nStem category\n\nMulti-stemmed      Single-stemmed", ylab = "E [Km]", zlab = "Total damage ratio (%)")
dev.off()

tiff("save/vis_gam_indi_02.png", width = 10, height = 8, units = "in", res = 300)
par(family = "serif", cex = 1)
vis.gam(model_list[[3]], view = c("bin_stem", "N"), theta = 130, color = "bw", xlab = "\n\nStem category\n\nMulti-stemmed      Single-stemmed", ylab = "N [Km]", zlab = "Total damage ratio (%)")
dev.off()

png_1 <- "save/vis_gam_indi_01.png"
png_2 <- "save/vis_gam_indi_02.png"

p3 <- ggplot() + 
  scale_x_continuous(limits = c(0, 8)) + 
  scale_y_continuous(limits = c(0, 8)) + 
  labs(x = NULL, y = NULL) + 
  geom_image(aes(x = 4, y = 4), image = png_1, size = 1.3) + 
  theme_bw(base_family = "serif") + 
  theme(panel.grid = element_blank(), 
        plot.margin = margin(t = 2, r = 2, b = 2, l = 2), 
        panel.border = element_blank(), 
        axis.text = element_blank(), 
        axis.ticks = element_blank(), 
        axis.title = element_blank()); p3

p4 <- ggplot() + 
  scale_x_continuous(limits = c(0, 8)) + 
  scale_y_continuous(limits = c(0, 8)) + 
  labs(x = NULL, y = NULL) + 
  geom_image(aes(x = 4, y = 4), image = png_2, size = 1.3) + 
  theme_bw(base_family = "serif") + 
  theme(panel.grid = element_blank(), 
        plot.margin = margin(t = 2, r = 2, b = 2, l = 2), 
        panel.border = element_blank(), 
        axis.text = element_blank(), 
        axis.ticks = element_blank(), 
        axis.title = element_blank()); p4

plot_grid(p2, plot_grid(p3, p4, nrow = 1), nrow = 2) + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.985), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.465), label = "(b)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.520), y = ggpp::as_npc(0.465), label = "(c)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S5.tiff", width = 16, height = 18, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

file.remove("save/vis_gam_indi_01.png")
file.remove("save/vis_gam_indi_02.png")
rm(data_anal, data_indi, model_list, model_resid, p1, p2, p3, p4, png_1, png_2)

# 11. figure S6 ------------------------------------------------------------------------------------
load(file = "data/data_indi.rdata")

model <- glmmTMB(cbind(n_damage_4, n_stem - n_damage_4) ~ H * bin_stem + (1 | site/plot) + (1 | species), family = binomial(link = "cloglog"), data = data_indi)
summary(model); effects::allEffects(model) |> plot(multiline = TRUE, type = "response")

range(data_indi$H)
data <- effects::allEffects(model, xlevels = list(H = seq(5, 28, 0.01)))[[1]] |> as.data.frame()
ggplot() + 
  geom_line(data = data |> filter(bin_stem == "single-stemmed"), aes(x = H, y = fit), color = "#aa71a4", linetype = 1) + 
  geom_line(data = data |> filter(bin_stem == "multi-stemmed"), aes(x = H, y = fit), color = "#2cc2da", linetype = 1) + 
  scale_x_continuous(limits = c(5, 28), breaks = c(5, 28)) + 
  scale_y_continuous(limits = c(0, 0.5), breaks = c(0, 0.5), labels = c("0", "50")) + 
  labs(x = "Tree height", y = "Crown broken ratio (%)") + 
  geom_segment(aes(x = 5), y = 0.465, xend = 7.5, yend = 0.465, color = "#aa71a4") + 
  annotate(geom = "text", x = 7.8, y = 0.465, label = "Single-stemmed tree", size = (9*0.35), family = "serif", hjust = "left") +
  geom_segment(aes(x = 5), y = 0.425, xend = 7.5, yend = 0.425, color = "#2cc2da") + 
  annotate(geom = "text", x = 7.8, y = 0.425, label = "Multi-stemmed tree", size = (9*0.35), family = "serif", hjust = "left") +
  annotate(geom = "text", x = 5, y = 0.5, label = expression("Stem category : Tree height "*italic(P)*" = 0.038 *"), size = (10*0.35), family = "serif", hjust = "left") +
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt"))

ggsave(file = "save/fig_S6.tiff", width = 12, height = 9, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_indi, model)

# 12. figure S7 ------------------------------------------------------------------------------------
load(file = "data/data_comm.rdata")
load(file = "save/part1_comm_list.rdata")
data_anal <- data_comm

model_resid <- simulateResiduals(model_list[[1]])
testSpatialAutocorrelation(model_resid, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")

p1 <- data_anal |> mutate(resid = residuals(simulateResiduals(model_list[[1]]))) |> 
  ggplot(aes(x = E, y = N, color = resid)) + 
  geom_point(size = 2) + 
  scale_color_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0.5) + 
  labs(title = "Spatial distribution of simulative residuals with GLMM", color = "Residuals", x = "E [Km]", y = "N [Km]") + 
  annotate(geom = "text", x = 12, y = 30, label = expression("Moran’s index = 0.398, "*italic(P)*" < 0.001"), size = (12*0.35), family = "serif", fontface = "bold") + 
  theme_minimal(base_family = "serif") + 
  theme(legend.position = c(0.9, 0.24)); p1

model_resid <- simulateResiduals(model_list[[2]])
testSpatialAutocorrelation(model_resid, x = data_anal$E, y = data_anal$N, plot = FALSE, alternative = "greater")

p2 <- data_anal |> mutate(resid = residuals(simulateResiduals(model_list[[2]]))) |> 
  ggplot(aes(x = E, y = N, color = resid)) + 
  geom_point(size = 2) + 
  scale_color_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0.5) + 
  labs(title = "Spatial distribution of simulative residuals with GAMM", color = "Residuals", x = "E [Km]", y = "N [Km]") + 
  annotate(geom = "text", x = 12, y = 30, label = expression("Moran’s index = −0.073, "*italic(P)*" = 1.000"), size = (12*0.35), family = "serif", fontface = "bold") + 
  theme_minimal(base_family = "serif") + 
  theme(legend.position = c(0.9, 0.24)); p2

tiff("save/vis_gam_comm_01.png", width = 10, height = 8, units = "in", res = 300)
par(family = "serif", cex = 1)
vis.gam(model_list[[2]], view = c("avg_stem", "E"), theta = 130, color = "bw", xlab = "Stem abundance", ylab = "E [Km]", zlab = "Total damage ratio (%)")
dev.off()

tiff("save/vis_gam_comm_02.png", width = 10, height = 8, units = "in", res = 300)
par(family = "serif", cex = 1)
vis.gam(model_list[[2]], view = c("avg_stem", "N"), theta = 130, color = "bw", xlab = "Stem abundance", ylab = "N [Km]", zlab = "Total damage ratio (%)")
dev.off()

png_1 <- "save/vis_gam_comm_01.png"
png_2 <- "save/vis_gam_comm_02.png"

p3 <- ggplot() + 
  scale_x_continuous(limits = c(0, 8)) + 
  scale_y_continuous(limits = c(0, 8)) + 
  labs(x = NULL, y = NULL) + 
  geom_image(aes(x = 4, y = 4), image = png_1, size = 1.3) + 
  theme_bw(base_family = "serif") + 
  theme(panel.grid = element_blank(), 
        plot.margin = margin(t = 2, r = 2, b = 2, l = 2), 
        panel.border = element_blank(), 
        axis.text = element_blank(), 
        axis.ticks = element_blank(), 
        axis.title = element_blank()); p3

p4 <- ggplot() + 
  scale_x_continuous(limits = c(0, 8)) + 
  scale_y_continuous(limits = c(0, 8)) + 
  labs(x = NULL, y = NULL) + 
  geom_image(aes(x = 4, y = 4), image = png_2, size = 1.3) + 
  theme_bw(base_family = "serif") + 
  theme(panel.grid = element_blank(), 
        plot.margin = margin(t = 2, r = 2, b = 2, l = 2), 
        panel.border = element_blank(), 
        axis.text = element_blank(), 
        axis.ticks = element_blank(), 
        axis.title = element_blank()); p4

plot_grid(p2, plot_grid(p3, p4, nrow = 1), nrow = 2) + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.985), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.465), label = "(b)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.520), y = ggpp::as_npc(0.465), label = "(c)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S7.tiff", width = 16, height = 18, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

file.remove("save/vis_gam_comm_01.png")
file.remove("save/vis_gam_comm_02.png")
rm(data_anal, data_comm, model_list, model_resid, p1, p2, p3, p4, png_1, png_2)

# 13. figure S8 ------------------------------------------------------------------------------------
load(file = "data/data_mult.rdata")

data_anal <- data_mult |> pivot_longer(cols = contains("PC1"), names_to = "trait", values_to = "value")
# glmmTMB(value ~ trait + (1 | site/plot), data = data_anal) |> summary()
gam(value ~ trait + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_anal, method = "REML") |> summary()
range(data_anal$value)

p1 <- ggplot(data_anal, aes(x = trait, y = value)) + 
  geom_jitter(aes(color = trait), width = 0.1, size = 0.8, alpha = 0.5, shape = 16) + 
  geom_violin(aes(fill = trait, color = trait), width = 0.9, alpha = 0.2, lwd = 0.4) + 
  geom_boxplot(aes(fill = trait, color = trait), width = 0.4, outlier.shape = NA, alpha = 0.4, lwd = 0.4) + 
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.91), xend = 2, yend = ggpp::as_npc(0.91)), color = "#000000", linewidth = 0.45) + 
  annotate(geom = "text", x = 1.5, y = ggpp::as_npc(0.96), label = expression("Trait PC1"^"n.s."), size = (9*0.35), family = "serif") + 
  scale_x_discrete(labels = c("Imputed data", "Original data")) + 
  scale_y_continuous(limits = c(-4.8, 7.2), breaks = c(-4.8, 7.2), labels = c("−5", "7.2")) + 
  scale_fill_manual(values = c("#ED7D31", "#4472C4")) + 
  scale_color_manual(values = c("#ED7D31", "#4472C4")) + 
  labs(x = NULL, y = "Value") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        legend.position = "none", 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p1

data_anal <- data_mult |> pivot_longer(cols = contains("PC2"), names_to = "trait", values_to = "value")
# glmmTMB(value ~ trait + (1 | site/plot), data = data_anal) |> summary()
gam(value ~ trait + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_anal, method = "REML") |> summary()
range(data_anal$value)

p2 <- ggplot(data_anal, aes(x = trait, y = value)) + 
  geom_jitter(aes(color = trait), width = 0.1, size = 0.8, alpha = 0.5, shape = 16) + 
  geom_violin(aes(fill = trait, color = trait), width = 0.9, alpha = 0.2, lwd = 0.4) + 
  geom_boxplot(aes(fill = trait, color = trait), width = 0.4, outlier.shape = NA, alpha = 0.4, lwd = 0.4) + 
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.91), xend = 2, yend = ggpp::as_npc(0.91)), color = "#000000", linewidth = 0.45) + 
  annotate(geom = "text", x = 1.5, y = ggpp::as_npc(0.96), label = expression("Trait PC2"^"n.s."), size = (9*0.35), family = "serif") + 
  scale_x_discrete(labels = c("Imputed data", "Original data")) + 
  scale_y_continuous(limits = c(-3.5, 6.4), breaks = c(-3.5, 6.4), labels = c("−3.5", "4")) + 
  scale_fill_manual(values = c("#ED7D31", "#4472C4")) + 
  scale_color_manual(values = c("#ED7D31", "#4472C4")) + 
  labs(x = NULL, y = "Value") + 
  theme_classic(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        legend.position = "none", 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p2

plot_grid(p1, p2, nrow = 1) + 
  annotate(geom = "text", x = ggpp::as_npc(0.018), y = ggpp::as_npc(0.98), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.518), y = ggpp::as_npc(0.98), label = "(b)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S8.tiff", width = 16, height = 7.2, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data_anal, data_mult, p1, p2)

# 14. figure S9 ------------------------------------------------------------------------------------
load(file = "data/data_PCA.rdata")
load(file = "data/data_mult.rdata")

p1 <- ggplot() + 
  geom_hex(data = data_PCA[[1]]$ind$coord, aes(x = Dim.1, y = Dim.2), bins = 20, linewidth = 0.3) + 
  scale_fill_gradientn(colors = c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")) + 
  geom_vline(xintercept = 0, linetype = 5, , linewidth = 0.4) + 
  geom_hline(yintercept = 0, linetype = 5, , linewidth = 0.4) + 
  geom_segment(data = bind_cols(data_PCA[[1]]$var$coord), aes(x = 0, y = 0, xend = Dim.1*6, yend = Dim.2*6, color = Dim.1*Dim.1 + Dim.2*Dim.2), 
    arrow = arrow(angle = 15, length = unit(0.075, "inches"), type = "closed"), linewidth = 0.6) + 
  scale_color_gradientn(colors = c("#E7B800", "#FC4E07")) + 
  labs(x = "Trait PC1 (58.91%)", y = "Trait PC2 (14.78%)", title = NULL, fill = NULL, color = NULL) + 
  annotate(geom = "text", x = -5.40, y = -0.50, label = "SLA", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  0.90, y =  5.60, label = "LeafN", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.60, y =  0.20, label = "SM", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.60, y = -0.50, label = "SL", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.20, y = -0.90, label = "SW", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  4.30, y = -3.20, label = "DM", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.50, y =  2.80, label = "Hmax", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.82, y =  0.80, label = "RDmax", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  5.00, y = -1.80, label = "WD", size = (9*0.35), family = "serif") + 
  annotate(geom = "text", x =  2.80, y =  0.80, label = "P50", size = (9*0.35), family = "serif") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.21)), label = "Counts", size = (10*0.35), family = "serif", fontface = "bold", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.11)), label = "Contribution", size = (10*0.35), family = "serif", fontface = "bold", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.95), y = ggpp::as_npc(0.04)), label = "High", size = (8*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.65), y = ggpp::as_npc(0.04)), label = "Low", size = (8*0.35), family = "serif", hjust = "left") + 
  scale_x_continuous(limits = c(-6, 6), breaks = c(-6, 0, 6), labels = c("−6", "0", "6")) + 
  scale_y_continuous(limits = c(-6, 6), breaks = c(-6, 0, 6), labels = c("−6", "0", "6")) + 
  Sylvan + 
  theme(legend.position = c(0.8, 0.12), 
        legend.text = element_blank(), 
        legend.ticks = element_blank(), 
        legend.background = element_blank(), 
        legend.key.height = unit(0.25, "cm"), 
        legend.key.width = unit(0.6, "cm"), 
        legend.direction = "horizontal"); p1

p2 <- data_PCA[[1]]$var$contrib |> as_tibble(rownames = "names") |> 
  mutate(names = factor(names, levels = c("T_P50", "T_WD", "T_RDmax", "T_Hmax", "T_DA", "T_SW", "T_SL", "T_SM", "T_LeafN", "T_SLA"), 
    labels = c("P50", "WD", "RDmax", "Hmax", "DM", "SW", "SL", "SM", "LeafN", "SLA"))) |> 
  ggplot(aes(x = names, y = Dim.1)) + 
  geom_col(fill = "#70a7ad", width = 0.5) + 
  geom_hline(aes(yintercept = 0)) + 
  coord_flip() + 
  scale_y_continuous(limits = c(0, 16)) + 
  labs(x = NULL, y = "Contribution (%)", title = "PC1") + 
  Sylvan + 
  theme(panel.border = element_blank(), 
        plot.title = element_text(hjust = 0.5, face = "plain"), 
        axis.line.x = element_line(color = "#000000", size = 0.5)); p2

p3 <- data_PCA[[1]]$var$contrib |> as_tibble(rownames = "names") |> 
  mutate(names = factor(names, levels = c("T_P50", "T_WD", "T_RDmax", "T_Hmax", "T_DA", "T_SW", "T_SL", "T_SM", "T_LeafN", "T_SLA"), 
    labels = c("P50", "WD", "RDmax", "Hmax", "DM", "SW", "SL", "SM", "LeafN", "SLA"))) |> 
  ggplot(aes(x = names, y = Dim.2)) + 
  geom_col(fill = "#70a7ad", width = 0.5) + 
  geom_hline(aes(yintercept = 0)) + 
  coord_flip() + 
  scale_y_continuous(limits = c(0, 64)) + 
  labs(x = NULL, y = "Contribution (%)", title = "PC2") + 
  Sylvan + 
  theme(panel.border = element_blank(), 
        plot.title = element_text(hjust = 0.5, face = "plain"), 
        axis.line.x = element_line(color = "#000000", size = 0.5)); p3

model <- gam(n_stem ~ T_Trait_PC1 + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_mult, method = "REML")
summary(model); r2(model); data_mult |> summarise(min = min(T_Trait_PC1), max = max(T_Trait_PC1))
data <- data.frame(T_Trait_PC1 = seq(-4.5, 6.5, 0.001), E = mean(data_mult$E), N = mean(data_mult$N), site = "x1", site_plot = "x1_A")
pred <- predict(model, data, type = "response", se.fit = TRUE)
data$fit <- pred$fit
data$se <- pred$se.fit
data$lower <- pred$fit - 1.96*pred$se.fit
data$upper <- pred$fit + 1.96*pred$se.fit

p4 <- ggplot() + 
  geom_point(data = data_mult, aes(x = T_Trait_PC1, y = n_stem), color = "#bfbfbf", shape = 16, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = T_Trait_PC1, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = T_Trait_PC1, y = fit), color = "#aa71a4") + 
  scale_x_continuous(limits = c(-4.5, 6.5), breaks = c(-4.5, 6.5), labels = c("4.5", "6.5")) + 
  scale_y_continuous(limits = c(0.92, 2.6), breaks = c(1, 1.7, 2.4)) + 
  labs(x = "Trait PC1", y = "Stem abundance") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.90)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  Sylvan; p4

model <- gam(n_stem ~ T_Trait_PC2 + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_mult, method = "REML")
summary(model); r2(model); data_mult |> summarise(min = min(T_Trait_PC2), max = max(T_Trait_PC2))
data <- data.frame(T_Trait_PC2 = seq(-3.5, 5.5, 0.001), E = mean(data_mult$E), N = mean(data_mult$N), site = "x1", site_plot = "x1_A")
pred <- predict(model, data, type = "response", se.fit = TRUE)
data$fit <- pred$fit
data$se <- pred$se.fit
data$lower <- pred$fit - 1.96*pred$se.fit
data$upper <- pred$fit + 1.96*pred$se.fit

p5 <- ggplot() + 
  geom_point(data = data_mult, aes(x = T_Trait_PC2, y = n_stem), color = "#bfbfbf", shape = 16, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = T_Trait_PC2, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = T_Trait_PC2, y = fit), color = "#aa71a4", linetype = 5) + 
  scale_x_continuous(limits = c(-3.5, 5.5), breaks = c(-3.5, 5.5), labels = c("−3.5", "5.5")) + 
  scale_y_continuous(limits = c(0.92, 2.6), breaks = c(1, 1.7, 2.4)) + 
  labs(x = "Trait PC2", y = "Stem abundance") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.90)), label = expression(italic(P)*" = 0.378      "), size = (9*0.35), family = "serif", hjust = "right") + 
  Sylvan + 
  theme(legend.position = "none"); p5

plot_grid(
  plot_grid(p1, plot_grid(p2, p3, nrow = 2), nrow = 1, rel_widths = c(2, 1)), 
  plot_grid(p4, p5, nrow = 1), nrow = 2, rel_heights = c(8, 4)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.02), y = ggpp::as_npc(0.980), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.68), y = ggpp::as_npc(0.980), label = "(b)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.68), y = ggpp::as_npc(0.650), label = "(c)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.02), y = ggpp::as_npc(0.318), label = "(d)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.52), y = ggpp::as_npc(0.318), label = "(e)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S9.tiff", width = 16, height = 16, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_mult, data_PCA, model, p1, p2, p3, p4, p5, pred)

# 15. figure S10 -----------------------------------------------------------------------------------
load(file = "save/part2_MuMIn_data.rdata")
data <- data_coef |> filter(type == "original_subset") |> mutate(Var2 = c("", "Trait PC1", "Basal area", "Tree height", "Forest stand", "Elevation"))

p1 <- ggplot(data, aes(x = 1, y = ratio)) + 
  geom_col(aes(fill = Var)) + 
  geom_text(aes(x = 1, y = cum_ratio, label = Var2), size = (10*0.35), family = "serif") + 
  geom_hline(data = mutate(data, n = cumsum(ratio)) |> filter(n != 1), aes(yintercept = n), color = "#bfbfbf", linewidth = 0.3) + 
  scale_x_continuous(expand = c(0, 0)) + 
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) + 
  scale_fill_manual(values = c("#66CCFF", "#4DA6D9", "#45C945", "#B3E67F", "#80C0A0", "#9575CD", "#9999CC")) + 
  labs(y = "Relative effect of estimates (%)", fill = NULL) + 
  theme_minimal(base_family = "serif") + 
  theme(plot.background = element_rect(fill = "#ffffff", color = "#ffffff"), 
        axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9, colour = "#000000"), 
        axis.text.x = element_blank(), 
        axis.title.x = element_blank(), 
        axis.line.y = element_line(), 
        axis.ticks.y = element_line(), 
        panel.grid = element_blank(), 
        legend.position = "none"); p1

p2 <- ggplot(data, aes(x = Estimate, y = desc(Var))) + 
  geom_vline(aes(xintercept = 0), alpha = 0.4) + 
  geom_errorbarh(aes(xmax = Estimate + 1.96 * SE, xmin = Estimate - 1.96 * SE, color = Var), height = 0, linewidth = 1.2, alpha = 0.4) + 
  geom_errorbarh(aes(xmax = Estimate + SE, xmin = Estimate - SE, color = Var), height = 0, linewidth = 2.4, alpha = 0.6) + 
  geom_point(aes(color = Var), shape = c(21, 19, 19, 19, 19, 19), fill = "#ffffff", size = 4, alpha = 1) + 
  geom_text(aes(x = Estimate + 1.96 * SE, y = desc(Var) + 0.05, label = Symbol), size = (10*0.35), family = "serif", hjust = "right") + 
  geom_rect(aes(xmin = 0.24, xmax = 0.52, ymin = -6.0, ymax = -4.4), fill = "#66ccff", alpha = 0.01) + 
  geom_point(aes(x = 0.30, -4.6), color = "#9575cd", fill = "#ffffff", shape = 21, size = 4) + 
  annotate(geom = "text", x = 0.35, y = -4.6, label = expression(italic(P)*" ≥ 0.05"), size = (9*0.35), family = "serif", hjust = "left") + 
  geom_point(aes(x = 0.30, -4.9), color = "#9575cd", fill = "#ffffff", shape = 19, size = 4) + 
  annotate(geom = "text", x = 0.35, y = -4.9, label = expression(italic(P)*" < 0.05"), size = (9*0.35), family = "serif", hjust = "left") + 
  geom_errorbarh(aes(xmax = 0.28, xmin = 0.48, y = -5.2), color = "#d5c8eb", height = 0, linewidth = 1.2) + 
  annotate(geom = "text", x = 0.38, y = -5.4, label = "95% CI", size = (9*0.35), family = "serif") + 
  geom_errorbarh(aes(xmax = 0.33, xmin = 0.43, y = -5.7), color = "#bface1", height = 0, linewidth = 2.4) + 
  annotate(geom = "text", x = 0.38, y = -5.9, label = "± SE", size = (9*0.35), family = "serif") + 
  scale_x_continuous(limits = c(-0.38, 0.54), expand = c(0, 0), breaks = c(-0.3, 0, 0.3), labels = c("−0.3", "0", "0.3")) + 
  scale_color_manual(values = c("#66CCFF", "#4DA6D9", "#45C945", "#B3E67F", "#80C0A0", "#9575CD", "#9999CC")) + 
  theme_bw(base_family = "serif") + 
  labs(x = "Parameter estimates", y = NULL) + 
  theme(panel.grid.major.x = element_blank(), 
        panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9, colour = "#000000"), 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank(), 
        axis.ticks = element_line(colour = "#000000", linewidth = 0.3), 
        panel.border = element_rect(fill = NA, colour = "#000000", linewidth = 0.8), 
        legend.position = "none"); p2

p3 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 2.5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.92, y = 0.5, label = expression("Adj. "*italic(R)^2*" = 0.78"), size = (10*0.35), family = "serif", fontface = "bold", hjust = "left"); p3

p4 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 7.3)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 0.5, label = expression("Moran’s index = −0.030; "*italic(P)*" = 0.965"), size = (10*0.35), family = "serif", fontface = "bold", hjust = "left"); p4

plot_grid(
  plot_grid(p3, NULL, p4, nrow = 1, align = "h", axis = "b", rel_widths = c(2.5, 0.2, 7.3)), 
  plot_grid(p1, NULL, p2, nrow = 1, align = "h", axis = "b", rel_widths = c(2.5, 0.2, 7.3)), 
  nrow =2, rel_heights = c(0.5, 13.5)) + 
  annotate(geom = "text", x = ggpp::as_npc(0.020), y = ggpp::as_npc(0.985), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.270), y = ggpp::as_npc(0.985), label = "(b)", size = (10*0.35), family = "serif") + 
  geom_segment(aes(x = ggpp::as_npc(0.17), y = ggpp::as_npc(0.081), xend = ggpp::as_npc(0.17), yend = ggpp::as_npc(0.042)), 
    arrow = arrow(angle = 15, length = unit(0.14, "cm"), type = "closed"), linewidth = 0.5) + 
  annotate(geom = "text", x = ggpp::as_npc(0.17), y = ggpp::as_npc(0.03), label = "Trait PC2", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S10.tiff", width = 14, height = 14, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_coef, p1, p2, p3, p4)

# 16. figure S11 -----------------------------------------------------------------------------------
load(file = "data/data_else.rdata")

# individual level --
data_anal <- data_else[[1]]
model <- gam(damage_2 ~ bin_stem + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re") + s(species, bs = "re"), family = binomial(link = "cloglog"), data = data_anal, method = "REML")
summary(model); r2(model)
data <- emmeans(model, ~ bin_stem, type = "response") |> data.frame() |> set_names("type", "estimate", "SE", "df", "CI_min", "CI_max")

p1 <- ggplot(data) + 
  geom_line(aes(x = type, y = estimate, group = 1), color = "#005f80", linewidth = 1) + 
  geom_segment(aes(x = type, y = estimate - SE, xend = type, yend = estimate + SE), color = "#f48a02", linewidth = 1) + 
  geom_point(aes(x = type, y = estimate), size = 3.6, fill = "#ffffff", shape = 21) + 
  scale_x_discrete(labels = c("single-stemmed    ", "    multi-stemmed")) + 
  scale_y_continuous(limits = c(0.003, 0.011), breaks = c(0.003, 0.007, 0.011), labels = c("0.3", "0.6", "1.1")) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = 0.111 ± 0.112"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression("Adj. "*italic(R)^2*" = 0.11"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" = 0.321"), size = (9*0.35), family = "serif", hjust = "right") + 
  labs(x = "Stem category", y = NULL) + 
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p1

# species level --
data_anal <- data_else[[2]] |> filter(n_tree > 17)
model <- glmmTMB(cbind(n_damage_2, n_tree - n_damage_2) ~ avg_stem + (1 | OLRE), family = binomial, data = data_anal)
summary(model); r.squaredGLMM(model); parameters::model_parameters(model, standardize = "refit") |> data.frame()
data_anal |> summarise(min = min(avg_stem), max = max(avg_stem))
data <- effects::allEffects(model, xlevels = list(avg_stem = seq(1.00, 2.4, 0.001)))[[1]] |> as.data.frame()

p2 <- ggplot() + 
  geom_point(data = data_anal, aes(x = avg_stem, y = n_damage_2/n_tree), color = "#bfbfbf", shape = 16, size = 1.6, alpha = 0.7) + 
  geom_ribbon(data = data, aes(x = avg_stem, y = fit, ymin = lower, ymax = upper), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = avg_stem, y = fit), color = "#aa71a4") + 
  scale_x_continuous(limits = c(1, 2.4), breaks = c(1, 1.7, 2.4)) + 
  scale_y_continuous(limits = c(0, 0.5), breaks = c(0, 0.25, 0.5), labels = c("0", "25", "50")) + 
  labs(x = "Stem abundance", y = NULL) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = −0.885 ± 0.260"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression(italic(R)[c]^2*" = 0.96, "*italic(R)[m]^2*" = 0.35"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" < 0.001***"), size = (9*0.35), family = "serif", hjust = "right") + 
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p2

# community level --
data_anal <- data_else[[3]]
model <- gam(cbind(n_damage_2, n_tree - n_damage_2) ~ avg_stem + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_anal, method = "REML")
summary(model); r2(model); parameters::model_parameters(model, standardize = "refit") |> data.frame()
data_anal |> summarise(min = min(avg_stem), max = max(avg_stem))
data <- emmeans(model, ~ avg_stem, at = list(avg_stem = seq(1.00, 2.8, 0.001)), type = "response") |> data.frame() |> set_names("avg_stem", "fit", "SE", "df", "CI_min", "CI_max")

p3 <- ggplot() + 
  geom_hex(data = data_anal, aes(x = avg_stem, y = n_damage_2/n_tree), bins = 20, linewidth = 0.3) + 
  scale_fill_gradientn(colors = c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")) + 
  geom_ribbon(data = data, aes(x = avg_stem, y = fit, ymin = CI_min, ymax = CI_max), fill = "#aa71a4", alpha = 0.2) + 
  geom_line(data = data, aes(x = avg_stem, y = fit), color = "#aa71a4", linetype = 2) + 
  scale_x_continuous(limits = c(1, 2.8), breaks = c(1, 1.9, 2.8)) + 
  scale_y_continuous(limits = c(0, 0.7), breaks = c(0, 0.35, 0.7), labels = c("0", "35", "70")) + 
  labs(x = "Stem abundance", y = NULL, fill = NULL) + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.94)), label = expression(italic(β)*" = −0.059 ± 0.070"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.84)), label = expression("Adj. "*italic(R)^2*" = 0.83"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.98), y = ggpp::as_npc(0.74)), label = expression(italic(P)*" = 0.401"), size = (9*0.35), family = "serif", hjust = "right") + 
  geom_text(aes(x = ggpp::as_npc(0.87), y = ggpp::as_npc(0.63)), label = "Counts", size = (8*0.35), family = "serif", fontface = "bold") + 
  geom_text(aes(x = ggpp::as_npc(0.84), y = ggpp::as_npc(0.54)), label = "High", size = (8*0.35), family = "serif", hjust = "left") + 
  geom_text(aes(x = ggpp::as_npc(0.84), y = ggpp::as_npc(0.36)), label = "Low", size = (8*0.35), family = "serif", hjust = "left") + 
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt"), 
        legend.position = c(0.8, 0.45), 
        legend.text = element_blank(), 
        legend.ticks = element_blank(), 
        legend.background = element_blank(), 
        legend.key.height = unit(0.2, "cm"), 
        legend.key.width = unit(0.2, "cm")); p3

p4 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        panel.background = element_rect(fill = "#ffffff"), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 0.5, y = 2.5, label = "Uprooting ratio (%)", size = (10*0.35), family = "serif", angle = 90); p4

p5 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Individual level", size = (10*0.35), family = "serif", fontface = "bold"); p5

p6 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Species level", size = (10*0.35), family = "serif", fontface = "bold"); p6

p7 <- ggplot() + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 5)) + 
  scale_y_continuous(expand = c(0, 0), limits = c(0, 1)) + 
  theme(axis.line = element_blank(), 
        axis.text = element_blank(), 
        axis.title = element_blank(), 
        axis.ticks = element_blank(), 
        plot.margin = margin(t = 0, r = 1, b = 0, l = 0), 
        panel.background = element_rect(fill = "#ffffff"), 
        panel.grid = element_blank()) + 
  annotate(geom = "text", x = 2.5, y = 0.5, label = "Community level", size = (10*0.35), family = "serif", fontface = "bold"); p7


plot_grid(NULL, p5, p6, p7, p4, p1, p2, p3, nrow = 2, rel_heights = c(0.5, 5), rel_widths = c(0.7, 5.1, 5.1, 5.1))
ggsave(file = "save/fig_S11.tiff", width = 15, height = 5.5, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data, data_anal, data_else, model, p1, p2, p3, p4, p5, p6, p7)

# 17. figure S12 -----------------------------------------------------------------------------------
load(file = "data/data_mult.rdata")

scale_z <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

data_anal <- data_mult |> select(quadrat:N, H:BA, altitude, contains("Trait"), n_stem, forest_age) |> mutate(across(H:F_Trait_PC2, ~ scale_z(.)))
model <- gam(n_stem ~ H + BA + F_Trait_PC1 + F_Trait_PC2 + altitude + forest_age + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), data = data_anal |> mutate(forest_age = factor(forest_age)))
summary(model); emmeans::emmeans(model, ~ forest_age) |> pairs(adjust = "tukey")

p1 <- emmeans::emmeans(model, ~ forest_age) |> data.frame() |> ggplot() + 
  geom_line(aes(x = forest_age, y = emmean, group = 1), color = "#005f80", linewidth = 1) + 
  geom_segment(aes(x = forest_age, y = lower.CL, xend = forest_age, yend = upper.CL), color = "#f48a02", linewidth = 1) + 
  geom_point(aes(x = forest_age, y = emmean), size = 3.6, fill = "#ffffff", shape = 21) + 
  scale_x_discrete(expand = c(0.1, 0), labels = c("ESF", "LSF", "OF")) + 
  scale_y_continuous(limits = c(1.12, 1.45), breaks = c(1.12, 1.45)) + 
  labs(x = "Forest stand", y = "Stem abundance") + 
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.93), xend = 3, yend = ggpp::as_npc(0.93)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 2, y = ggpp::as_npc(0.94), label = "**", size = (10*0.35), family = "serif") +
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.87), xend = 2, yend = ggpp::as_npc(0.87)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 1.5, y = ggpp::as_npc(0.88), label = "**", size = (10*0.35), family = "serif") +
  geom_segment(aes(x = 2, y = ggpp::as_npc(0.81), xend = 3, yend = ggpp::as_npc(0.81)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 2.5, y = ggpp::as_npc(0.84), label = "n.s.", size = (10*0.35), family = "serif") +
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p1

model_01 <- glmmTMB(cbind(n_damage_1, n_tree - n_damage_1) ~ forest_age + (1 | site/plot), family = binomial, data = data_anal |> mutate(forest_age = factor(forest_age)))
model <- gam(cbind(n_damage_1, n_tree - n_damage_1) ~ forest_age + te(E, N) + s(site, bs = "re") + s(site_plot, bs = "re"), family = binomial, data = data_mult |> mutate(forest_age = factor(forest_age)))
summary(model); emmeans::emmeans(model, ~ forest_age) |> pairs(adjust = "tukey")

p2 <- emmeans::emmeans(model, ~ forest_age) |> data.frame() |> mutate(emmean = exp(emmean)/(1 + exp(emmean)), lower.CL = exp(lower.CL)/(1 + exp(lower.CL)), upper.CL = exp(upper.CL)/(1 + exp(upper.CL))) |> 
  ggplot() + 
  geom_line(aes(x = forest_age, y = emmean, group = 1), color = "#005f80", linewidth = 1) + 
  geom_segment(aes(x = forest_age, y = lower.CL, xend = forest_age, yend = upper.CL), color = "#f48a02", linewidth = 1) + 
  geom_point(aes(x = forest_age, y = emmean), size = 3.6, fill = "#ffffff", shape = 21) + 
  scale_x_discrete(expand = c(0.1, 0), labels = c("ESF", "LSF", "OF")) + 
  scale_y_continuous(limits = c(0.02, 0.18), breaks = c(0.02, 0.18)) + 
  labs(x = "Forest stand", y = "Total damage ratio (%)") + 
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.93), xend = 3, yend = ggpp::as_npc(0.93)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 2, y = ggpp::as_npc(0.94), label = "***", size = (10*0.35), family = "serif") +
  geom_segment(aes(x = 1, y = ggpp::as_npc(0.87), xend = 2, yend = ggpp::as_npc(0.87)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 1.5, y = ggpp::as_npc(0.88), label = "***", size = (10*0.35), family = "serif") +
  geom_segment(aes(x = 2, y = ggpp::as_npc(0.81), xend = 3, yend = ggpp::as_npc(0.81)), color = "#000000", linewidth = 0.6) + 
  annotate(geom = "text", x = 2.5, y = ggpp::as_npc(0.84), label = "n.s.", size = (10*0.35), family = "serif") +
  theme_bw(base_family = "serif") + 
  theme(axis.title = element_text(size = 10), 
        axis.text = element_text(size = 9), 
        panel.grid = element_blank(), 
        plot.margin = margin(t = 2, b = 2, l = 2, r = 2, "pt")); p2

plot_grid(p1, p2, nrow = 1) + 
  annotate(geom = "text", x = ggpp::as_npc(0.014), y = ggpp::as_npc(0.98), label = "(a)", size = (10*0.35), family = "serif") + 
  annotate(geom = "text", x = ggpp::as_npc(0.514), y = ggpp::as_npc(0.98), label = "(b)", size = (10*0.35), family = "serif")
ggsave(file = "save/fig_S12.tiff", width = 16, height = 7.2, units = "cm", dpi = 300, limitsize = FALSE, bg = "#ffffff")

rm(data_anal, data_mult, model, p1, p2, Sylvan, scale_z)
