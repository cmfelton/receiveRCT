## NOTE: Various versions of ChatGPT assisted with writing code for this project.

library(cowplot)
library(colorspace)
library(patchwork)

dat <- readRDS(here("data", "tidy_data.rds"))

###########################################
## REVERSE-CODE AND STANDARDIZE OUTCOMES 
###########################################

reverse_code <- TRUE

if (reverse_code == TRUE) {
  
  vars <- c("DS_index",
            "anxiety_index", 
            "depress_index",
            "trauma_index")
  
  mins <- c(1, 0, 0, 0)
  maxs <- c(5, 4, 4, 10)
  
  names(mins) <- vars
  names(maxs) <- vars
  
  reverse_code <- function(x, min_val = NULL, max_val = NULL) {
    rev_x <- max_val + min_val - x
  }
  
  ## map reverse_code across vars + "T1_", "T2_", "T3_", naming
  ## the new versions var + "_rv"
  
  dat <- dat %>%
    mutate(
      across(
        .cols = all_of(
          c(outer(c("T1_", "T2_", "T3_"), vars, paste0))
        ),
        .fns = ~ {
          base_var <- sub("^T[123]_", "", cur_column())
          reverse_code(.x,
                       min_val = mins[base_var],
                       max_val = maxs[base_var])
        },
        .names = "{.col}_rv"
      )
    )
}

std_outcomes <- TRUE

if (std_outcomes == TRUE) {
  
  vars <- c("repent_index",
            "abs_index",
            "compassion_index",
            "benev_index",
            "comm_index",
            "DS_index",
            "anxiety_index", 
            "depress_index",
            "trauma_index",
            "flourish_index",
            "DS_index_rv",
            "anxiety_index_rv", 
            "depress_index_rv",
            "trauma_index_rv")
  
  # named vector of baseline SDs (T1)
  sds <- map_dbl(vars, ~ sd(dat[[paste0("T1_", .x)]], na.rm = TRUE))
  means <- map_dbl(vars, ~ mean(dat[[paste0("T1_", .x)]], na.rm = TRUE))
  names(sds) <- vars
  names(means) <- vars
  
  standardize_post <- function(var_name) {
    outcome <- sub("^T[0-9]+_", "", cur_column())
    (var_name - means[outcome]) / sds[outcome]
  }
  
  dat <- dat %>%
    mutate(
      across(
        all_of(c(paste0("T1_", vars), paste0("T2_", vars), paste0("T3_", vars))),
        standardize_post,
        .names = "{.col}_std"
      )
    )
}

####################
## GET ITT RESULTS
####################

# inefficient code; could (should) be rewritten with pmap

for_map_df <- data.frame(
  outcome = c("T2_repent_index_std",
              "T2_abs_index_std",
              "T2_compassion_index_std",
              "T2_benev_index_std",
              "T2_comm_index_std",
              "T2_DS_index_std",
              "T2_anxiety_index_std", 
              "T2_depress_index_std",
              "T2_trauma_index_std",
              "T2_flourish_index_std"),
  bonf = c(rep(FALSE, 2), rep(TRUE, 8))
)

res_df <- map2(.x = for_map_df$outcome,
               .y = for_map_df$bonf,
               .f = ~get_ITT_results(dat,
                                     outcome = .x,
                                     treat = "treat",
                                     bonf = .y,
                                     n_hypotheses = 10,
                                     specification = "full")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_main_df.rds"))

# supplementary analyses w/ alternate regression specifications

res_df <- map2(.x = for_map_df$outcome,
               .y = for_map_df$bonf,
               .f = ~get_ITT_results(dat,
                                     outcome = .x,
                                     treat = "treat",
                                     bonf = .y,
                                     n_hypotheses = 10,
                                     specification = "demorelbase")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_demorelbase_df.rds"))

res_df <- map2(.x = for_map_df$outcome,
               .y = for_map_df$bonf,
               .f = ~get_ITT_results(dat,
                                     outcome = .x,
                                     treat = "treat",
                                     bonf = .y,
                                     n_hypotheses = 10,
                                     specification = "demobase")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_demobase_df.rds"))

res_df <- map2(.x = for_map_df$outcome,
               .y = for_map_df$bonf,
               .f = ~get_ITT_results(dat,
                                     outcome = .x,
                                     treat = "treat",
                                     bonf = .y,
                                     n_hypotheses = 10,
                                     specification = "relbase")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_relbase_df.rds"))

res_df <- map2(.x = for_map_df$outcome,
               .y = for_map_df$bonf,
               .f = ~get_ITT_results(dat,
                                     outcome = .x,
                                     treat = "treat",
                                     bonf = .y,
                                     n_hypotheses = 10,
                                     specification = "baseonly")) %>%
  bind_rows()

saveRDS(res_df, here("results", "CCA_baseonly_df.rds"))

###################
## GET ITT PLOTS
###################

res_df <- readRDS(here("results", "CCA_main_df.rds"))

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
  write_csv(here("results", "ITT_results.csv"))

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

ggsave(here("results", "primary_ITT.pdf"), height = 3.3, width = 7.2, units = "in", device = cairo_pdf)
ggsave(here("results", "primary_ITT.jpg"), height = 3.3, width = 7.2, units = "in")
ggsave(here("results", "primary_ITT.svg"), height = 3.3, width = 7.2, units = "in")

# creating patch for secondary outcomes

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

ggsave(here("results", "second_ITT_patch.pdf"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in", device = cairo_pdf)

ggsave(here("results", "second_ITT_patch.jpg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")

ggsave(here("results", "second_ITT_patch.svg"), plot = p_patch,
       height = 7.3, width = 6.3, units = "in")


####################
## GET ITTc BOUNDS
####################


map_df <- data.frame(outcome_name = c(rep(c("T2_repent_index_std",
                                            "T2_abs_index_std",
                                            "T2_compassion_index_std",
                                            "T2_benev_index_std",
                                            "T2_comm_index_std",
                                            "T2_DS_index_std",
                                            "T2_anxiety_index_std", 
                                            "T2_depress_index_std",
                                            "T2_trauma_index_std",
                                            "T2_flourish_index_std"), each = 4)),
                     comply_name = c(rep(c("weak_comp",
                                           "mod_weak_comp",
                                           "mod_strong_comp",
                                           "strong_comp"), times = 10)),
                     alpha = c(rep(0.05, 8), rep(0.05/10, 32)))

map_list <- list(outcome_name_vec = map_df$outcome_name,
                 comply_name_vec = map_df$comply_name,
                 alpha_vec = map_df$alpha)

set.seed(1)

bounds_df <- pmap(map_df, function(outcome_name, comply_name, alpha) {
  get_one_bounds(
    treat = "treat",
    outcome_name = outcome_name,
    comply_name = comply_name,
    alpha = alpha,
    dat = dat
  )
}) %>%
  bind_rows()

# reorder comply_type to be 

bounds_df$comply_type <- fct_relevel(bounds_df$comply_type, "strong_comp", "mod_strong_comp",
                                     "mod_weak_comp", "weak_comp")

bounds_df$comply_type <- fct_recode(bounds_df$comply_type,
                                    "Weak" = "weak_comp",
                                    "Mod-Weak" = "mod_weak_comp",
                                    "Mod-Strong" = "mod_strong_comp",
                                    "Strong" = "strong_comp")

bounds_df$comply_type <- fct_relevel(bounds_df$comply_type, "Strong", "Mod-Strong",
                                     "Mod-Weak", "Weak")

bounds_df %>%
  mutate(upper_bound = round(upper_bound, digits = 2),
         lower_bound = round(lower_bound, digits = 2),
         CI_upper = round(CI_upper, digits = 2),
         CI_lower = round(CI_lower, digits = 2)) %>%
  write_csv(here("results", "bounds.csv"))

## primary outcomes

#bounds_df_prim <- bounds_df %>%
#  filter(outcome == "T2_repent_index" | outcome == "T2_abs_index")

{
  
  p1 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_abs_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-1,2.4)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.text = element_text(size = 14),
          axis.title.y = element_text(size = 16, margin = margin(r = 15)),
          text = element_text(family = "Arial")) +
    ylab("Compliance Level") +
    ggtitle("Absolution with God")
  
  p2 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_repent_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-1,2.4)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.text.y = element_blank(),
          axis.title.y = element_blank(),
          axis.text = element_text(size = 14),
          text = element_text(family = "Arial")) +
    ylab("Compliance Level") +
    ggtitle("Repentance with God")
  
  patch_xlab <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "Complier ITT Bounds in Standardized Units \nwith 95% Confidence Intervals", size = 5, family = "Arial") +
    theme_void() #+
  #theme(text = element_text(family = "Arial"))
  
  patched_plots <- (p1 + p2) / patch_xlab +
    plot_layout(heights = c(1, 0.2))
  
  ggsave(here("results", "patch_primary.pdf"), patched_plots, device = cairo_pdf, width = 8, height = 4, units = "in")
  
  }

## secondary positive outcomes

{
  
  p1 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_compassion_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_blank(),
          axis.ticks.x.top = element_blank(),
          axis.text = element_text(size = 14),
          axis.text.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Compassion from God")
  
  p2 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_benev_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_blank(),
          axis.ticks.x.top = element_blank(),
          axis.text.y = element_blank(),
          axis.title.y = element_blank(),
          axis.text = element_text(size = 14),
          axis.text.x = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Benevolence of God")
  
  p3 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_comm_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.title.y = element_blank(),
          axis.text = element_text(size = 14),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Communion with God")
  
  p4 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_DS_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.title.y = element_blank(),
          axis.text = element_text(size = 14),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Divine Struggles")
  
  #patch_xlab <- ggplot() +
  #  annotate("text", x = 0.5, y = 0.5, 
  #           label = "Complier ITT Bounds with 95% Confidence Intervals", 
  #           size = 5, family = "Arial") +
  #  theme_void() #+
  #theme(text = element_text(family = "Arial"))
  
  #main_grid <- (p1 + p2) / (p3 + p4)
  
  patch_xlab <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, 
             label = "Complier ITT Bounds in Standardized Units \nwith 95% Bonferroni-Corrected Confidence Intervals", 
             size = 6,
             family = "Arial") +
    theme_void() 
  
  patch_ylab <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "Compliance Level", size = 6, angle = 90,
             family = "Arial") +
    theme_void() 
  
  #p1 <- p1 + theme(plot.margin = margin(b = 10))
  #p2 <- p2 + theme(plot.margin = margin(b = 10))
  
  #p3 <- p3 + theme(plot.margin = margin(t = 10))
  #p4 <- p4 + theme(plot.margin = margin(t = 10))
  
  design <- "
YAB
YCD
.XX
"
  
  patched_plots <- wrap_plots(
    Y = patch_ylab,
    A = p1, B = p2,
    C = p3, D = p4,
    X = patch_xlab,
    design = design
  ) +
    plot_layout(
      widths = c(0.08, 1, 1),
      heights = c(1, 1, 0.4)
    )
  
  ggsave(here("results", "patch_sec_theo.pdf"), patched_plots, 
         device = cairo_pdf, width = 9, height = 6, units = "in")
  
}

## secondary negative outcomes

{
  
  p1 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_flourish_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_blank(),
          axis.ticks.x.top = element_blank(),
          axis.text = element_text(size = 14),
          axis.text.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Flourishing Index")
  
  p2 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_trauma_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_blank(),
          axis.ticks.x.top = element_blank(),
          axis.text = element_text(size = 14),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Moral Trauma Symptoms")
  
  p3 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_depress_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.text = element_text(size = 14),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Depression Symptoms")
  
  p4 <- ggplot(data = bounds_df[bounds_df$outcome == "T2_anxiety_index_std",], aes(y = comply_type)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed", color = "gray50", linewidth = 0.7) +
    geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), linewidth = 1, width = 0.1, 
                   color = desaturate(lighten("#0072B2", .4), .3)) +
    geom_errorbarh(aes(xmin = lower_bound, xmax = upper_bound), linewidth = 3, width = 0,
                   color = desaturate(darken("#0072B2", .2), .3)) +
    scale_x_continuous(sec.axis = dup_axis(labels = NULL, name = NULL),
                       limits = c(-2.1,2.3)) +
    theme_minimal_hgrid() +
    theme(axis.line.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x = element_line(color = "black", linewidth = 0.7),
          axis.ticks.x.top = element_blank(),
          axis.text.y = element_blank(),
          axis.title.y = element_blank(),
          axis.text = element_text(size = 14),
          axis.ticks.y = element_blank(),
          text = element_text(family = "Arial")) +
    ggtitle("Anxiety Symptoms")
  
  patch_xlab <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, 
             label = "Complier ITT Bounds in Standardized Units \nwith 95% Bonferroni-Corrected Confidence Intervals", 
             size = 6,
             family = "Arial") +
    theme_void() 
  
  patch_ylab <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "Compliance Level", size = 6, angle = 90,
             family = "Arial") +
    theme_void() 
  
  design <- "
YAB
YCD
.XX
"
  
  patched_plots <- wrap_plots(
    Y = patch_ylab,
    A = p1, B = p2,
    C = p3, D = p4,
    X = patch_xlab,
    design = design
  ) +
    plot_layout(
      widths = c(0.08, 1, 1),
      heights = c(1, 1, 0.4)
    )
  
  ggsave(here("results", "patch_sec_MH.pdf"), patched_plots, 
         device = cairo_pdf, width = 9, height = 6, units = "in")
  
}




###########################
## PERIOD / TRT ARM MEANS
###########################

## NOTE: all the bootstrapping takes ~5-10 minutes on a 2020 MacBook Air;
## could (should) be made faster by parallelizing

get_mean_plot_df <- function(varname) {
  
  means_df <- get_period_means(dat, "treat", varname)
  
  bs_df <- get_bootstrap_means(dat, "treat", varname, n_boot = 5000)
  
  bs_res <- get_bs_CI(bs_df)
  
  mean_bs <- left_join(bs_res, means_df, by = "treat") 
  
  out_df <- mean_bs %>%
    pivot_longer(cols = contains("outcome"),
                 names_to = c("period", ".value"),
                 names_pattern = "^(t\\d+)_(.*)") %>%
    mutate(treat = ifelse(treat == 1, "Immediate Treatment", "Delayed Treatment"),
           varname = varname)
  
  out_df$treat <- fct_relevel(out_df$treat, "Immediate Treatment")
  
  return(out_df)
  
}

means_df <- map(.x = c("repent_index",
                       "abs_index",
                       "compassion_index",
                       "benev_index",
                       "comm_index",
                       "DS_index",
                       "anxiety_index", 
                       "depress_index",
                       "trauma_index",
                       "flourish_index"),
                .f = ~get_mean_plot_df(varname = .x)) %>%
  bind_rows()

saveRDS(means_df, here("results", "means_df.rds"))

## main results (standardized and reverse-coded)

set.seed(1)

means_df <- map(.x = c("repent_index_std",
                       "abs_index_std",
                       "compassion_index_std",
                       "benev_index_std",
                       "comm_index_std",
                       "DS_index_rv_std",
                       "anxiety_index_rv_std", 
                       "depress_index_rv_std",
                       "trauma_index_rv_std",
                       "flourish_index_std"),
                .f = ~get_mean_plot_df(varname = .x)) %>%
  bind_rows()

saveRDS(means_df, here("results", "means_std_df.rds"))

## patch 1

repent_df <- means_df %>%
  filter(varname == "repent_index_std")

abs_df <- means_df %>%
  filter(varname == "abs_index_std")

global_max <- means_df |>
  filter(varname == "abs_index_std" | varname == "repent_index_std") |>
  select(outcome_upper) |>
  max() + 0.02

global_min <- means_df |>
  filter(varname == "abs_index_std" | varname == "repent_index_std") |>
  select(outcome_lower) |>
  min() - 0.02

p1 <- ggplot(repent_df, aes(x = period, y = outcome, 
                            color = treat, shape = treat, fill = treat,
                            group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5))
  ) + 
  ggtitle("Repentance with God")

p2 <- ggplot(abs_df, aes(x = period, y = outcome, 
                         color = treat, shape = treat, fill = treat,
                         group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_blank()
  ) + 
  ggtitle("Absolution from God")

p_patch <- (p1 + p2 + 
              plot_layout(widths = c(1, 1), guides = "collect")) &   # equal width, collect legends
  theme(
    legend.position = "bottom" 
  )

ggsave(here("results", "patch_means_1.pdf"), plot = p_patch, height = 3.75, width = 7.6, units = "in",
       device = cairo_pdf)

## patch 2

comp_df <- means_df %>%
  filter(varname == "compassion_index_std")

benev_df <- means_df %>%
  filter(varname == "benev_index_std")

comm_df <- means_df %>%
  filter(varname == "comm_index_std")

DS_df <- means_df %>%
  filter(varname == "DS_index_rv_std")

global_max <- means_df |>
  filter(varname == "compassion_index_std" | varname == "benev_index_std"
         | varname == "comm_index_std" | varname == "DS_index_rv_std") |>
  select(outcome_upper) |>
  max() + 0.02

global_min <- means_df |>
  filter(varname == "compassion_index_std" | varname == "benev_index_std"
         | varname == "comm_index_std" | varname == "DS_index_rv_std") |>
  select(outcome_lower) |>
  min() - 0.02

p1 <- ggplot(comp_df, aes(x = period, y = outcome, 
                          color = treat, shape = treat, fill = treat,
                          group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5))
  ) + 
  ggtitle("Compassion from God")

p2 <- ggplot(comm_df, aes(x = period, y = outcome, 
                          color = treat, shape = treat, fill = treat,
                          group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_blank()
  ) + 
  ggtitle("Communion with God")

p3 <- ggplot(benev_df, aes(x = period, y = outcome, 
                           color = treat, shape = treat, fill = treat,
                           group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5))
  ) + 
  ggtitle("Benevolent God Image")

p4 <- ggplot(DS_df, aes(x = period, y = outcome, 
                        color = treat, shape = treat, fill = treat,
                        group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_blank()
  ) + 
  ggtitle("Divine Struggles*")


patch_ylab <- ggplot() +
  annotate("text", x = 0.5, y = 0.5, label = "Mean Standardized Score", size = 6, angle = 90,
           family = "Arial") +
  theme_void() 

design <- "
YAB
YCD
.XX
"

p_patch <- wrap_plots(
  Y = patch_ylab,
  A = p1, B = p2,
  C = p3, D = p4,
  X = guide_area(),        # <- this panel will contain the shared legend
  design = design
) +
  plot_layout(
    widths  = c(0.08, 1, 1),
    heights = c(1, 1, 0.12),  # add a third row height for the legend
    guides  = "collect"       # collect legends from A–D into X
  ) &
  theme(legend.position = "bottom")

p_patch

ggsave(here("results", "patch_means_2.pdf"), plot = p_patch, height = 6, width = 7.6, units = "in",
       device = cairo_pdf)


flourish_df <- means_df %>%
  filter(varname == "flourish_index_std")

trauma_df <- means_df %>%
  filter(varname == "trauma_index_rv_std")

depress_df <- means_df %>%
  filter(varname == "depress_index_rv_std")

anxiety_df <- means_df %>%
  filter(varname == "anxiety_index_rv_std")

global_max <- means_df |>
  filter(varname == "flourish_index_std" | varname == "trauma_index_rv_std"
         | varname == "depress_index_rv_std" | varname == "anxiety_index_rv_std") |>
  select(outcome_upper) |>
  max() + 0.02

global_min <- means_df |>
  filter(varname == "flourish_index_std" | varname == "trauma_index_rv_std"
         | varname == "depress_index_rv_std" | varname == "anxiety_index_rv_std") |>
  select(outcome_lower) |>
  min() - 0.02

p1 <- ggplot(flourish_df, aes(x = period, y = outcome, 
                              color = treat, shape = treat, fill = treat,
                              group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5))
  ) + 
  ggtitle("Individual Flourishing")

p2 <- ggplot(trauma_df, aes(x = period, y = outcome, 
                            color = treat, shape = treat, fill = treat,
                            group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_blank()
  ) + 
  ggtitle("Moral Trauma Symptoms*")

p3 <- ggplot(depress_df, aes(x = period, y = outcome, 
                             color = treat, shape = treat, fill = treat,
                             group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5))
  ) + 
  ggtitle("Depression Symptoms*")

p4 <- ggplot(anxiety_df, aes(x = period, y = outcome, 
                             color = treat, shape = treat, fill = treat,
                             group = treat)) +
  geom_line(position = position_dodge(width = .15), linewidth = 1) +
  geom_point(position = position_dodge(width = .15), size = 4) +
  geom_errorbar(aes(ymax = outcome_upper, ymin = outcome_lower), width = 0.1,
                position = position_dodge(width = .15)) +
  scale_fill_manual(values = c("#009E73", "#56B4E9"), 
                    breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_color_manual(values = c("#009E73", "#56B4E9"), 
                     breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_shape_manual(values = c(17,16), breaks = c("Immediate Treatment", "Delayed Treatment")) +
  scale_y_continuous(name = "Mean Standardized Score", limits = c(global_min, global_max)) +
  scale_x_discrete(labels = c("Baseline", "3 Weeks", "6 Weeks"),
                   sec.axis = dup_axis(labels = NULL, name = NULL)) +
  theme_minimal_hgrid() +
  theme(
    text = element_text(family = "Arial", size = 16),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size=14),
    axis.title = element_text(size=16),
    legend.position = "none",
    legend.margin = margin(5, 5, 5, 5),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_blank()
  ) + 
  ggtitle("Anxiety Symptoms*")


patch_ylab <- ggplot() +
  annotate("text", x = 0.5, y = 0.5, label = "Mean Standardized Score", size = 6, angle = 90,
           family = "Arial") +
  theme_void() 

design <- "
YAB
YCD
.XX
"

p_patch <- wrap_plots(
  Y = patch_ylab,
  A = p1, B = p2,
  C = p3, D = p4,
  X = guide_area(),        # <- this panel will contain the shared legend
  design = design
) +
  plot_layout(
    widths  = c(0.08, 1, 1),
    heights = c(1, 1, 0.12),  # add a third row height for the legend
    guides  = "collect"       # collect legends from A–D into X
  ) &
  theme(legend.position = "bottom")

p_patch

ggsave(here("results", "patch_means_3.pdf"), plot = p_patch, height = 6, width = 7.6, units = "in",
       device = cairo_pdf)

###################
## ALPHAs
###################

library(psych)

estimate_alpha <- function(index_name, items) {
  
  periods <- c("T1", "T2", "T3")
  
  bind_rows(lapply(periods, function(period) {
    
    vars <- paste0(period, "_", items)
    
    alpha_est <- psych::alpha(dat[, vars], warnings = FALSE)$total$raw_alpha
    
    tibble(
      index = index_name,
      period = period,
      alpha = alpha_est
    )
    
  }))
}

alpha_df <- bind_rows(
  estimate_alpha("Repentance with God",
                 paste0("RWG_", 1:4)),
  estimate_alpha("Absolution from God",
                 paste0("RWG_", 5:8)),
  estimate_alpha("Moral Trauma Symptoms",
                 paste0("MT_", 1:10)),
  estimate_alpha("Individual Flourishing",
                 c("FL_LS","FL_HP","FL_PH","FL_MH",
                   "FL_ML","FL_PL","FL_CR","FL_SR",
                   "FL_PG","FL_DG")),
  estimate_alpha("Divine Struggles",
                 paste0("DS_", 1:5)),
  estimate_alpha("Benevolent God Image",
                 paste0("VoG_", 1:5)),
  estimate_alpha("Communion with God",
                 paste0("CWG_", 1:12)),
  estimate_alpha("Anxiety Symptoms",
                 paste0("BSI_", c(2,4,6,7,9,12))),
  estimate_alpha("Depression Symptoms",
                 paste0("BSI_", c(1,3,5,8,10,11))),
  estimate_alpha("Compassion from God",
                 paste0("MMDFS_", c(1,2,4,6)))
  
)

alpha_df %>%
  mutate(alpha = round(alpha, digits = 2)) %>%
  write_csv(here("results", "alphas.csv"))

library(fastDummies)

dat <- dummy_cols(dat, select_columns = "denom_clean")

covariates <- c("Sex_1", "Age", "Education_3", "Education_4", "Education_5",
                "Marital_stat_1", "Marital_stat_2", "Marital_stat_3", 
                "Marital_stat_4", "Ethnicity_1", "Ethnicity_2", 
                "Ethnicity_3", "Ethnicity_4", "denom_clean_Catholic",                                                                                                           
                "denom_clean_Other", "denom_clean_Protestant",  
                "T1_repent_index", "T1_abs_index",                                                                                                               
                "T1_compassion_index", "T1_benev_index",                                                                                                             
                "T1_comm_index", "T1_DS_index",                                                                                                                
                "T1_anxiety_index", "T1_depress_index",                                                                                                           
                "T1_trauma_index", "T1_flourish_index")

baseline_table <- function(covariates) {
  
  tibble(variable = covariates) %>%
    mutate(
      Total = map_dbl(variable,
                      ~ mean(dat[[.x]], na.rm = TRUE)),
      Treated = map_dbl(variable,
                        ~ mean(dat[[.x]][dat[["treat"]] == 1],
                               na.rm = TRUE)),
      Control = map_dbl(variable,
                        ~ mean(dat[[.x]][dat[["treat"]] == 0],
                               na.rm = TRUE))
    )
}

demo_tab <- baseline_table(covariates)

demo_tab %>%
  mutate(Total = round(Total, 2),
         Treated = round(Treated, 2),
         Control = round(Control, 2)) %>%
  write_csv(here("results", "demo_tab.csv"))

####################
## INATTENTION TABLE
####################

summarize_atq <- function(dat) {
  
  # Intermediate ATQ pass indicators
  atq_dat <- dat %>%
    dplyr::select(treat, contains("ATQ"), contains("missing")) %>%
    mutate(
      T11_pass = ifelse(ATQ_1_T1 == 4, 1, 0),
      T12_pass = ifelse(ATQ_2_T1 == 6, 1, 0),
      T21_pass = ifelse(ATQ_1_T2 == 4, 1, 0),
      T22_pass = ifelse(ATQ_2_T2 == 6, 1, 0),
      T31_pass = ifelse(ATQ_1_T3 == 2, 1, 0),
      T32_pass = ifelse(ATQ_2_T3 == 4, 1, 0)
    )
  
  ## 1) ATQ_T2 / ATQ_T3 pass rates by ATQ_T1_combined
  atq_res_long <- dat %>%
    group_by(ATQ_T1_combined) %>%
    summarize(
      prop2_pass = mean(ATQ_T2_combined == "Pass", na.rm = TRUE),
      prop3_pass = mean(ATQ_T3_combined == "Pass", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_longer(
      cols = c(prop2_pass, prop3_pass),
      names_to = "wave",
      values_to = "value"
    ) %>%
    mutate(
      stat = paste0(
        "prop_", wave, "_by_ATQ_T1_combined_", ATQ_T1_combined
      )
    ) %>%
    select(stat, value)
  
  ## 2) Overall pass rates for each attention check
  pass_rates_long <- atq_dat %>%
    summarise(
      across(
        matches("^T[123][12]_pass$"),
        ~ mean(.x, na.rm = TRUE)
      )
    ) %>%
    pivot_longer(
      everything(),
      names_to = "attention_check",
      values_to = "value"
    ) %>%
    mutate(
      stat = paste0("overall_pass_rate_", attention_check)
    ) %>%
    select(stat, value)
  
  ## 3) Cross-failures within wave (pass one, fail the other)
  cross_failures_long <- tibble(
    wave = c("T1", "T2", "T3"),
    pass1_fail2 = c(
      mean(atq_dat$T12_pass[atq_dat$T11_pass == 1] == 0, na.rm = TRUE),
      mean(atq_dat$T22_pass[atq_dat$T21_pass == 1] == 0, na.rm = TRUE),
      mean(atq_dat$T32_pass[atq_dat$T31_pass == 1] == 0, na.rm = TRUE)
    ),
    pass2_fail1 = c(
      mean(atq_dat$T11_pass[atq_dat$T12_pass == 1] == 0, na.rm = TRUE),
      mean(atq_dat$T21_pass[atq_dat$T22_pass == 1] == 0, na.rm = TRUE),
      mean(atq_dat$T31_pass[atq_dat$T32_pass == 1] == 0, na.rm = TRUE)
    )
  ) %>%
    pivot_longer(
      cols = c(pass1_fail2, pass2_fail1),
      names_to = "type",
      values_to = "value"
    ) %>%
    mutate(
      stat = paste0("cross_failure_", type, "_", wave)
    ) %>%
    select(stat, value)
  
  ## 4) Among T1 pass–pass, proportion failing at least one T2 check
  t2_fail_given_t1_both_pass <- atq_dat %>%
    filter(T11_pass == 1, T12_pass == 1) %>%
    summarise(
      value = mean(T21_pass == 0 | T22_pass == 0, na.rm = TRUE)
    ) %>%
    mutate(
      stat = "prop_T2_fail_given_T1_both_pass"
    ) %>%
    select(stat, value)
  
  ## 5) Proportion failing any attention check (T1–T3)
  failed_any_long <- atq_dat %>%
    summarise(
      value = mean(
        if_any(matches("^T[123][12]_pass$"), ~ . == 0),
        na.rm = TRUE
      )
    ) %>%
    mutate(
      stat = "prop_failed_any_check_T1_to_T3"
    ) %>%
    select(stat, value)
  
  ## 6) Proportion failing any attention check in T1 or T2
  failed_any12_long <- atq_dat %>%
    summarise(
      value = mean(
        if_any(matches("^T[12][12]_pass$"), ~ . == 0),
        na.rm = TRUE
      )
    ) %>%
    mutate(
      stat = "prop_failed_any_check_T1_to_T2"
    ) %>%
    select(stat, value)
  
  # Bind all results into one long tibble
  bind_rows(
    atq_res_long,
    pass_rates_long,
    cross_failures_long,
    t2_fail_given_t1_both_pass,
    failed_any_long,
    failed_any12_long
  )
}

overall_tab <- summarize_atq(dat)
trt_tab <- summarize_atq(dat[dat$treat == 1,])
ctrl_tab <- summarize_atq(dat[dat$treat == 0,])


####################
## HISTOGRAMS
####################

for_plots <- dat %>%
  filter(T2_missing == 0)

for_plots$var_bin <- cut(for_plots[["T2_abs_index"]], breaks = 10)

for_plots <- for_plots %>%
  mutate(treat = as.factor(treat)) %>%
  count(treat, var_bin) %>%
  mutate(n = ifelse(treat == 0, -1*n, n),
         treat = ifelse(treat == 1, "Treated", "Control"),
         var_bin = as.numeric(str_extract(var_bin, "(?<=, ).*(?=\\])")))

test_df <- for_plots %>%
  mutate(var_bin = str_extract(var_bin, "(?<=,).*?(?=\\])"))


#######

get_histograms <- function(varname, goodname) {
  
  plot_name <- paste0(varname, "_hist.pdf")
  
  for_plots <- dat %>%
    filter(T2_missing == 0)
  
  for_plots$var_bin <- cut(for_plots[[varname]], breaks = 11)
  
  for_plots <- for_plots %>%
    mutate(treat = as.factor(treat)) %>%
    count(treat, var_bin) %>%
    mutate(n = ifelse(treat == 0, -1*n, n),
           treat = ifelse(treat == 1, "Treated", "Control"),
           var_bin = as.numeric(str_extract(var_bin, "(?<=,).*?(?=\\])")))
  
  bar_width <- ((max(for_plots$var_bin) - min(for_plots$var_bin)) / 12) - .01
  
  plot_lim <- max(abs(for_plots$n)) + 5
  
  ggplot(for_plots, aes(x = var_bin, y = n, fill = treat)) + 
    geom_col(width = bar_width) +
    coord_flip() +
    scale_x_continuous(name = goodname) +
    scale_y_continuous(name = "Number of Respondents",
                       labels = ~abs(.),
                       limits = c(-1*plot_lim, plot_lim)) +
    scale_fill_manual(values = c("#0072B2", "#D55E00"), name = "") +
    theme_minimal_grid() +
    theme(
      axis.ticks.x = element_blank(),
      axis.ticks.y = element_blank(),
      axis.line.y.left = element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=16),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      legend.position = "top",
      legend.title = element_text(size = 14),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      )) +
    guides(fill = guide_legend(title.position = "top"))
  
  ggsave(here("results", plot_name), height = 4.5, width = 3.5, units = "in",
         device = cairo_pdf)
  
}  

var_vec <- c("T2_repent_index",
             "T2_abs_index",
             "T2_compassion_index",
             "T2_benev_index",
             "T2_comm_index",
             "T2_DS_index",
             "T2_anxiety_index", 
             "T2_depress_index",
             "T2_trauma_index",
             "T2_flourish_index")

name_vec <- c("Repentance from God",
              "Absolution from God",
              "Compassion from God",
              "Benevolence from God",
              "Communion with God",
              "Divine Struggles",
              "Anxiety Symptoms", 
              "Depression Symptoms",
              "Moral Trauma Symptoms",
              "Individual Flourishing")

map2(.x = var_vec,
     .y = name_vec,
     .f = ~get_histograms(varname = .x,
                          goodname = .y))

ggplot(for_plots, aes(x = T2_abs_index, y = n, fill = treat)) +
  geom_col(aes(color = treat),
           position = "identity",
           alpha = 0.4,
           width = 0.23 
  ) +
  theme_minimal_hgrid()



###################
## COMPLIANCE TABLE
###################



compliance_tab <- dat %>%
  filter(treat == 1) %>%
  mutate(weak_comp = ifelse(T2_missing == 1, 0, weak_comp),
         mod_weak_comp = ifelse(T2_missing == 1, 0, mod_weak_comp),
         mod_strong_comp = ifelse(T2_missing == 1, 0, mod_strong_comp),
         strong_comp = ifelse(T2_missing == 1, 0, strong_comp)) %>%
  dplyr::select(weak_comp,
                mod_weak_comp, 
                mod_strong_comp, 
                strong_comp) %>%
  summarize(prop_weak = mean(weak_comp),
            prop_modw = mean(mod_weak_comp),
            prop_mods = mean(mod_strong_comp),
            prop_strong = mean(strong_comp))

get_means_sd <- function(dat, treat, outcome) {
  
  t1_name <- paste0("T1_", outcome)
  t2_name <- paste0("T2_", outcome)
  t3_name <- paste0("T3_", outcome)
  
  means_tab <- dat %>%
    group_by(!!sym(treat)) %>%
    summarize(t1_outcome_mean = mean(!!sym(t1_name), na.rm = TRUE),
              t2_outcome_mean = mean(!!sym(t2_name), na.rm = TRUE),
              t3_outcome_mean = mean(!!sym(t3_name), na.rm = TRUE))
  
  sds_tab <- dat %>%
    group_by(!!sym(treat)) %>%
    summarize(t1_outcome_sd = sd(!!sym(t1_name), na.rm = TRUE),
              t2_outcome_sd = sd(!!sym(t2_name), na.rm = TRUE),
              t3_outcome_sd = sd(!!sym(t3_name), na.rm = TRUE))
  
  means_sds <- left_join(means_tab, sds_tab, by = "treat") %>%
    mutate(varname = outcome)
  
  return(means_sds)
  
}

vars <- c("repent_index",
          "abs_index",
          "compassion_index",
          "benev_index",
          "comm_index",
          "DS_index",
          "anxiety_index", 
          "depress_index",
          "trauma_index",
          "flourish_index")

means_sds <- map(.x = vars,
                 .f = ~get_means_sd(dat, "treat", outcome = .x)) %>%
  bind_rows()

means_tab <- means_sds %>%
  mutate(treat = if_else(treat == 1, "trt", "ctrl")) %>%
  pivot_longer(
    cols = contains("outcome"),
    names_to   = c("time", "stat"),
    names_pattern = "(t[123])_outcome_(mean|sd)",
    values_to  = "value"
  ) %>%
  pivot_wider(
    names_from  = stat,
    values_from = value
  ) %>%
  mutate(
    mean_sd = sprintf("%.2f \u00b1 %.2f", mean, sd)
  ) %>%
  select(varname, treat, time, mean_sd) %>%
  pivot_wider(
    names_from  = c(time, treat),
    values_from = mean_sd,
    names_glue  = "{time}_mean_{treat}"
  )

means_tab <- means_tab[c(1:6,10,7:9) , c(1,5,2,6,3,7,4)]

means_tab

write_csv(means_tab, here("results", "period_means.csv"))

sum(is.na(dat$T2_abs_index))

dat %>%
  group_by(treat) %>%
  summarize(sumNA = sum(is.na(T2_abs_index)))


