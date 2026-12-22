## NOTE: Various versions of ChatGPT assisted with writing code for this project.

### inefficient code; could (should) turn into function and map

## demorelbase

res_df <- readRDS(here("results", "CCA_demorelbase_df.rds"))

res_df$outcome <- fct_recode(res_df$outcome,
                             "Repentance with God" = "T2_repent_index_std",
                             "Absolution from God" = "T2_abs_index_std",
                             "Compassion from God" = "T2_compassion_index_std",
                             "Benevolent God Image" = "T2_benev_index_std",
                             "Individual Flourishing" = "T2_flourish_index_std",
                             "Communion with God" = "T2_comm_index_std",
                             "Moral Trauma Symptoms" = "T2_trauma_index_std",
                             "Divine Struggles" = "T2_DS_index_std",
                             "Depression Symptoms" = "T2_depress_index_std",
                             "Anxiety Symptoms" = "T2_anxiety_index_std")

res_df$estimator <- fct_relevel(res_df$estimator, "Lin", "DiM")

res_df %>%
  mutate(estimate = round(estimate, digits = 2),
         ci_upper = round(ci_upper, digits = 2),
         ci_lower = round(ci_lower, digits = 2)) %>%
  write_csv(here("results", "ITT_results_demorelbase.csv"))

primary_df <- res_df %>%
  filter(outcome == "Repentance with God" | outcome == "Absolution from God")

primary_df$outcome <- fct_reorder(primary_df$outcome, desc(primary_df$estimate))

second_RS_df <- res_df %>%
  filter(outcome == "Compassion from God" | outcome == "Benevolent God Image" |
           outcome == "Communion with God" | outcome == "Divine Struggles")

second_RS_df$outcome <- fct_reorder(second_RS_df$outcome, second_RS_df$estimate)

second_MH_df <- res_df %>%
  filter(outcome == "Anxiety Symptoms" | outcome == "Moral Trauma Symptoms" |
           outcome == "Depression Symptoms" | outcome == "Individual Flourishing")

second_MH_df$outcome <- fct_relevel(second_MH_df$outcome, "Moral Trauma Symptoms", "Depression Symptoms", "Anxiety Symptoms")

## plots

ggplot(data = primary_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.73),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)
  ) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4  
      )
    )
  )

ggsave(here("results", "primary_ITT_demorelbase.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)

p1 <- ggplot(data = second_RS_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        axis.title.x = element_blank(),
        legend.position = "none") +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Religion/Spirituality Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p2 <- ggplot(data = second_MH_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.26),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Other Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p_patch <- (p1 +
              p2 + 
              plot_layout(heights = c(1, 1.07)))

p_patch

ggsave(here("results", "second_ITT_patch_demorelbase.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch_demorelbase.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch_demorelbase.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")


### demobase

res_df <- readRDS(here("results", "CCA_demobase_df.rds"))

res_df$outcome <- fct_recode(res_df$outcome,
                             "Repentance with God" = "T2_repent_index_std",
                             "Absolution from God" = "T2_abs_index_std",
                             "Compassion from God" = "T2_compassion_index_std",
                             "Benevolent God Image" = "T2_benev_index_std",
                             "Individual Flourishing" = "T2_flourish_index_std",
                             "Communion with God" = "T2_comm_index_std",
                             "Moral Trauma Symptoms" = "T2_trauma_index_std",
                             "Divine Struggles" = "T2_DS_index_std",
                             "Depression Symptoms" = "T2_depress_index_std",
                             "Anxiety Symptoms" = "T2_anxiety_index_std")

res_df$estimator <- fct_relevel(res_df$estimator, "Lin", "DiM")

res_df %>%
  mutate(estimate = round(estimate, digits = 2),
         ci_upper = round(ci_upper, digits = 2),
         ci_lower = round(ci_lower, digits = 2)) %>%
  write_csv(here("results", "ITT_results_demobase.csv"))

primary_df <- res_df %>%
  filter(outcome == "Repentance with God" | outcome == "Absolution from God")

primary_df$outcome <- fct_reorder(primary_df$outcome, desc(primary_df$estimate))

second_RS_df <- res_df %>%
  filter(outcome == "Compassion from God" | outcome == "Benevolent God Image" |
           outcome == "Communion with God" | outcome == "Divine Struggles")

second_RS_df$outcome <- fct_reorder(second_RS_df$outcome, second_RS_df$estimate)

second_MH_df <- res_df %>%
  filter(outcome == "Anxiety Symptoms" | outcome == "Moral Trauma Symptoms" |
           outcome == "Depression Symptoms" | outcome == "Individual Flourishing")

second_MH_df$outcome <- fct_relevel(second_MH_df$outcome, "Moral Trauma Symptoms", "Depression Symptoms", "Anxiety Symptoms")

## plots

ggplot(data = primary_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.73),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)
  ) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4  
      )
    )
  )

ggsave(here("results", "primary_ITT_demobase.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)

p1 <- ggplot(data = second_RS_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        axis.title.x = element_blank(),
        legend.position = "none") +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Religion/Spirituality Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p2 <- ggplot(data = second_MH_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.26),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Other Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p_patch <- (p1 +
              p2 + 
              plot_layout(heights = c(1, 1.07)))

p_patch

ggsave(here("results", "second_ITT_patch_demobase.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch_demobase.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch_demobase.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

### relbase

res_df <- readRDS(here("results", "CCA_relbase_df.rds"))

res_df$outcome <- fct_recode(res_df$outcome,
                             "Repentance with God" = "T2_repent_index_std",
                             "Absolution from God" = "T2_abs_index_std",
                             "Compassion from God" = "T2_compassion_index_std",
                             "Benevolent God Image" = "T2_benev_index_std",
                             "Individual Flourishing" = "T2_flourish_index_std",
                             "Communion with God" = "T2_comm_index_std",
                             "Moral Trauma Symptoms" = "T2_trauma_index_std",
                             "Divine Struggles" = "T2_DS_index_std",
                             "Depression Symptoms" = "T2_depress_index_std",
                             "Anxiety Symptoms" = "T2_anxiety_index_std")

res_df$estimator <- fct_relevel(res_df$estimator, "Lin", "DiM")

res_df %>%
  mutate(estimate = round(estimate, digits = 2),
         ci_upper = round(ci_upper, digits = 2),
         ci_lower = round(ci_lower, digits = 2)) %>%
  write_csv(here("results", "ITT_results_relbase.csv"))

primary_df <- res_df %>%
  filter(outcome == "Repentance with God" | outcome == "Absolution from God")

primary_df$outcome <- fct_reorder(primary_df$outcome, desc(primary_df$estimate))

second_RS_df <- res_df %>%
  filter(outcome == "Compassion from God" | outcome == "Benevolent God Image" |
           outcome == "Communion with God" | outcome == "Divine Struggles")

second_RS_df$outcome <- fct_reorder(second_RS_df$outcome, second_RS_df$estimate)

second_MH_df <- res_df %>%
  filter(outcome == "Anxiety Symptoms" | outcome == "Moral Trauma Symptoms" |
           outcome == "Depression Symptoms" | outcome == "Individual Flourishing")

second_MH_df$outcome <- fct_relevel(second_MH_df$outcome, "Moral Trauma Symptoms", "Depression Symptoms", "Anxiety Symptoms")

## plots

ggplot(data = primary_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.73),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)
  ) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4  
      )
    )
  )

ggsave(here("results", "primary_ITT_relbase.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)

p1 <- ggplot(data = second_RS_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        axis.title.x = element_blank(),
        legend.position = "none") +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Religion/Spirituality Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p2 <- ggplot(data = second_MH_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.26),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Other Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p_patch <- (p1 +
              p2 + 
              plot_layout(heights = c(1, 1.07)))

p_patch

ggsave(here("results", "second_ITT_patch_relbase.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch_relbase.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch_relbase.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

### baseonly

res_df <- readRDS(here("results", "CCA_baseonly_df.rds"))

res_df$outcome <- fct_recode(res_df$outcome,
                             "Repentance with God" = "T2_repent_index_std",
                             "Absolution from God" = "T2_abs_index_std",
                             "Compassion from God" = "T2_compassion_index_std",
                             "Benevolent God Image" = "T2_benev_index_std",
                             "Individual Flourishing" = "T2_flourish_index_std",
                             "Communion with God" = "T2_comm_index_std",
                             "Moral Trauma Symptoms" = "T2_trauma_index_std",
                             "Divine Struggles" = "T2_DS_index_std",
                             "Depression Symptoms" = "T2_depress_index_std",
                             "Anxiety Symptoms" = "T2_anxiety_index_std")

res_df$estimator <- fct_relevel(res_df$estimator, "Lin", "DiM")

res_df %>%
  mutate(estimate = round(estimate, digits = 2),
         ci_upper = round(ci_upper, digits = 2),
         ci_lower = round(ci_lower, digits = 2)) %>%
  write_csv(here("results", "ITT_results_baseonly.csv"))

primary_df <- res_df %>%
  filter(outcome == "Repentance with God" | outcome == "Absolution from God")

primary_df$outcome <- fct_reorder(primary_df$outcome, desc(primary_df$estimate))

second_RS_df <- res_df %>%
  filter(outcome == "Compassion from God" | outcome == "Benevolent God Image" |
           outcome == "Communion with God" | outcome == "Divine Struggles")

second_RS_df$outcome <- fct_reorder(second_RS_df$outcome, second_RS_df$estimate)

second_MH_df <- res_df %>%
  filter(outcome == "Anxiety Symptoms" | outcome == "Moral Trauma Symptoms" |
           outcome == "Depression Symptoms" | outcome == "Individual Flourishing")

second_MH_df$outcome <- fct_relevel(second_MH_df$outcome, "Moral Trauma Symptoms", "Depression Symptoms", "Anxiety Symptoms")

## plots

ggplot(data = primary_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.73),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)
  ) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4  
      )
    )
  )

ggsave(here("results", "primary_ITT_baseonly.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)

p1 <- ggplot(data = second_RS_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        axis.title.x = element_blank(),
        legend.position = "none") +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Religion/Spirituality Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p2 <- ggplot(data = second_MH_df, aes(x = estimate, y = outcome, fill = estimator, color = estimator)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, 
                position = ggstance::position_dodgev(height = .7)) +
  geom_point(aes(size = estimator, shape = estimator),
             position = ggstance::position_dodgev(height = .7)) +
  scale_color_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = "gray70", 
                                "Lin" = "#D55E00"),
                     breaks = c("DiM", "Lin")) +
  scale_fill_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = "gray70", 
                               "Lin" = "#D55E00"),
                    breaks = c("DiM", "Lin")) +
  scale_shape_manual(labels = c("DiM",
                                "OLS"),
                     values = c("DiM" = 16,
                                "Lin" = 18),
                     breaks = c("DiM", "Lin")) +
  scale_size_manual(labels = c("DiM",
                               "OLS"),
                    values = c("DiM" = 5,
                               "Lin" = 6),
                    breaks = c("DiM", "Lin")) +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.26),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Other Outcomes") +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 4
      )
    )
  )

p_patch <- (p1 +
              p2 + 
              plot_layout(heights = c(1, 1.07)))

p_patch

ggsave(here("results", "second_ITT_patch_baseonly.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch_baseonly.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch_baseonly.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")


### M-ESTIMATOR
## inefficient code

library(MASS)

#' @param treat treatment indicator vector taking on vals 0, 1
#' @param outcome outcome vector
#' @param covariates matrix of covariates
get_lin_est_m <- function(outcome,
                          treat,
                          covariates) {
  
  if (length(treat) != length(outcome)) {
    stop("Treatment and outcome vectors must be the same length.")
  }
  
  if (is.numeric(treat) == FALSE) {
    stop("Treatment vector must be numeric.")
  }
  
  if (is.numeric(outcome) == FALSE) {
    stop("Outcome vector must be numeric.")
  }
  
  # demeaning covariates
  covariates <- scale(covariates, scale = FALSE)
  
  covariates[is.na(covariates)] <- 0
  
  # running Lin's regression
  lin_fit <- rlm(outcome ~ treat*covariates,
                 psi = psi.bisquare,
                 maxit = 100)
  ITT_est <- unname(lin_fit$coefficients["treat"])
  
  return(ITT_est)
  
}

#' @param dat data.frame
#' @param outcome name of outcome variable in dat as a string
#' @param treat name of treatment variable in dat as a string; variable must take on 0,1, and NA only
get_ITT_results_m <- function(dat,
                              outcome,
                              treat) {
  
  baseline_outcome <- str_replace(outcome, "T2_", "T1_")
  
  for_lin <- dat %>%
    dplyr::select(!!sym(treat), !!sym(outcome), T1_missing, T2_missing,
                  pro_dummy, Severity, T1_service_attend, T1_private_pray, 
                  T1_read_bible, !!sym(baseline_outcome)) %>%
    filter(T2_missing == 0) %>%
    dplyr::select(-c(T1_missing, T2_missing))
  
  outcome_vec <- for_lin %>%
    dplyr::select(!!sym(outcome)) %>%
    unlist()
  
  treat_vec <- for_lin %>%
    dplyr::select(!!sym(treat)) %>%
    unlist()
  
  covariates <- for_lin %>%
    dplyr::select(-any_of(c(treat, outcome))) %>% 
    as.matrix()
  
  lin_res <- get_lin_est_m(outcome = outcome_vec,
                           treat = treat_vec,
                           covariates = covariates)
  
  res_df <- data.frame(
    outcome = outcome,
    estimate = lin_res
  )
  
  return(res_df)
  
}

res_df <- map(.x = c("T2_repent_index_std",
                     "T2_abs_index_std",
                     "T2_compassion_index_std",
                     "T2_benev_index_std",
                     "T2_comm_index_std",
                     "T2_DS_index_std",
                     "T2_anxiety_index_std", 
                     "T2_depress_index_std",
                     "T2_trauma_index_std",
                     "T2_flourish_index_std"),
              .f = ~get_ITT_results_m(dat,
                                      outcome = .x,
                                      treat = "treat")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_m_ests_relbase.rds"))

get_ITT_m_bs <- function(bs_num = NULL) {
  
  dat_for_boot <- dat %>%
    dplyr::select(treat, T1_missing, T2_missing,
                  Sex_1, Education_3, Education_4, Marital_stat_1,
                  Marital_stat_2, Marital_stat_3, Ethnicity_1, Ethnicity_2, Ethnicity_3,
                  Age, pro_dummy, Severity, T1_service_attend, T1_private_pray, 
                  T1_read_bible, T1_repent_index_std, T1_abs_index_std, 
                  T1_compassion_index_std, T1_benev_index_std,
                  T1_comm_index_std, T1_DS_index_std, T1_anxiety_index_std, 
                  T1_depress_index_std, T1_trauma_index_std, T1_flourish_index_std,
                  T2_repent_index_std, T2_abs_index_std, T2_compassion_index_std, T2_benev_index_std,
                  T2_comm_index_std, T2_DS_index_std, T2_anxiety_index_std, 
                  T2_depress_index_std, T2_trauma_index_std, T2_flourish_index_std) %>%
    filter(T2_missing == 0) 
  
  trt_bs <- dat_for_boot[dat_for_boot$treat == 1,]
  ctr_bs <- dat_for_boot[dat_for_boot$treat == 0,]
  
  trt_bs <- trt_bs[sample(1:nrow(trt_bs), replace = TRUE),]
  ctr_bs <- ctr_bs[sample(1:nrow(ctr_bs), replace = TRUE),]
  
  dat_for_boot <- bind_rows(trt_bs, ctr_bs)
  
  res_df <- map(.x = c("T2_repent_index_std",
                       "T2_abs_index_std",
                       "T2_compassion_index_std",
                       "T2_benev_index_std",
                       "T2_comm_index_std",
                       "T2_DS_index_std",
                       "T2_anxiety_index_std", 
                       "T2_depress_index_std",
                       "T2_trauma_index_std",
                       "T2_flourish_index_std"),
                .f = ~get_ITT_results_m(dat_for_boot,
                                        outcome = .x,
                                        treat = "treat")) %>%
    bind_rows() %>%
    mutate(bs_num = bs_num)
  
  return(res_df)
  
}
  
set.seed(1)  

res_df <- map(.x = 1:5000,
              .f = ~get_ITT_m_bs(bs_num = .x)) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_m_est_df.rds"))

#res_df <- readRDS(here("results", "CCA_m_est_df.rds"))

bs_primary_df <- res_df %>%
  filter(outcome == "T2_repent_index_std" | outcome == "T2_abs_index_std") %>%
  group_by(outcome) %>%
  summarize(ci_upper = quantile(estimate, .975),
            ci_lower = quantile(estimate, .025))

bs_secondary_df <- res_df %>%
  filter(outcome != "T2_repent_index_std" & outcome != "T2_abs_index_std") %>%
  group_by(outcome) %>%
  summarize(bs_se = sd(estimate))

est_df <- readRDS(here("results", "CCA_m_ests_relbase.rds"))

bs_df <- left_join(est_df, bs_primary_df, by = "outcome")

bs_df <- left_join(bs_df, bs_secondary_df, by = "outcome")

bs_df <- bs_df %>%
  mutate(ci_upper = case_when(
    is.na(ci_upper) ~ estimate + qnorm(1-0.005)*bs_se,
    .default = ci_upper
  ),
  ci_lower = case_when(
    is.na(ci_lower) ~ estimate - qnorm(1-0.005)*bs_se,
    .default = ci_lower
  ))

### plots

bs_df$outcome <- fct_recode(bs_df$outcome,
                             "Repentance with God" = "T2_repent_index_std",
                             "Absolution from God" = "T2_abs_index_std",
                             "Compassion from God" = "T2_compassion_index_std",
                             "Benevolent God Image" = "T2_benev_index_std",
                             "Individual Flourishing" = "T2_flourish_index_std",
                             "Communion with God" = "T2_comm_index_std",
                             "Moral Trauma Symptoms" = "T2_trauma_index_std",
                             "Divine Struggles" = "T2_DS_index_std",
                             "Depression Symptoms" = "T2_depress_index_std",
                             "Anxiety Symptoms" = "T2_anxiety_index_std")

bs_df %>%
  mutate(estimate = round(estimate, digits = 2),
         ci_upper = round(ci_upper, digits = 2),
         ci_lower = round(ci_lower, digits = 2)) %>%
  write_csv(here("results", "ITT_results_m.csv"))

primary_df <- bs_df %>%
  filter(outcome == "Repentance with God" | outcome == "Absolution from God")

primary_df$outcome <- fct_reorder(primary_df$outcome, desc(primary_df$estimate))

second_RS_df <- bs_df %>%
  filter(outcome == "Compassion from God" | outcome == "Benevolent God Image" |
           outcome == "Communion with God" | outcome == "Divine Struggles")

second_RS_df$outcome <- fct_relevel(second_RS_df$outcome, "Divine Struggles", "Communion with God",
                                    "Benevolent God Image")

second_MH_df <- bs_df %>%
  filter(outcome == "Anxiety Symptoms" | outcome == "Moral Trauma Symptoms" |
           outcome == "Depression Symptoms" | outcome == "Individual Flourishing")

second_MH_df$outcome <- fct_relevel(second_MH_df$outcome, "Moral Trauma Symptoms", "Depression Symptoms", "Anxiety Symptoms")

## plots

ggplot(data = primary_df, aes(x = estimate, y = outcome)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, color = "#0072B2") +
  geom_point(size = 5, color = "#0072B2") +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.73),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)
  ) +
  ylab("") +
  xlab("Estimate in Standardized Units") 

ggsave(here("results", "primary_ITT_m.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)
ggsave(here("results", "primary_ITT_m.jpg"), height = 3.3, width = 7.2, units = "in")
ggsave(here("results", "primary_ITT_m.svg"), height = 3.3, width = 7.2, units = "in")


p1 <- ggplot(data = second_RS_df, aes(x = estimate, y = outcome)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, color = "#0072B2") +
  geom_point(size = 5, color = "#0072B2") +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        axis.title.x = element_blank(),
        legend.position = "none") +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Religion/Spirituality Outcomes")

p2 <- ggplot(data = second_MH_df, aes(x = estimate, y = outcome)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.1, color = "#0072B2") +
  geom_point(size = 5, color = "#0072B2") +
  scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                     limits = c(-0.8,0.91)) +
  theme_minimal_hgrid() +
  theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x = element_line(color = "black", linewidth = 0.7),
        axis.ticks.x.top = element_blank(),
        axis.text = element_text(size = 14),
        axis.title.y = element_text(size = 16, margin = margin(r = 15)),
        text = element_text(family = "Arial"),
        legend.position = "inside",
        legend.position.inside = c(.75,.26),
        legend.title = element_blank(),
        legend.text  = element_text(size = 12),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.margin = margin(5, 5, 5, 5)) +
  ylab("") +
  xlab("Estimate in Standardized Units") +
  ggtitle("Other Outcomes") 

p_patch <- (p1 +
              p2 + 
              plot_layout(heights = c(1, 1.07)))

p_patch

ggsave(here("results", "second_ITT_patch_m.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch_m.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch_m.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")