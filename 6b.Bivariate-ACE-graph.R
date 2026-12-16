# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 5 = Make bar graph for ACE estimates 
# Data file: /Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/BivACE_Combined_311024.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: Age-at-first-birth, Withchild, emotional intercept x3 reporters, emotional slope x3 reporters, externalizing intercept x3 reporters, externalizing slope x3 reporters
# Modified by Meredith Han

# ----------------------------------------------------------------------------------------------------------------------

# Install packages 
library(OpenMx)
library(psych)
library(foreign)
library(Hmisc)
library(dplyr)
library(ggplot2)
library(tidyr)
library(tidyverse)
library(paletteer) #for colour schemes

setwd("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Bivariate")
outFileStem <- "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Bivariate"

# Read in datafile 
data <- read.csv("BivACE_cont-ord_250826_merged.csv")

# Only keep Cox-significant predictors
vars_to_keep <- c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher",
                  "Extslopeparent", "Extslopeself", "Extslopeteacher",
                  "Emointerceptparent", "Emointerceptself", "Emointerceptteacher",
                  "Emoslopeself")  # Removed Emoslopeteacher (not sig in Cox, p=0.09)

data <- data[data$Variable %in% vars_to_keep, ]

# Rename for readability
data_mentalhealth <- data %>%
  mutate(Variable = recode(Variable, 
                           "Extinterceptparent"  = "Conduct intercept parent-report",
                           "Extinterceptself"    = "Conduct intercept self-report",
                           "Extinterceptteacher" = "Conduct intercept teacher-report",
                           "Extslopeparent"      = "Conduct slope parent-report",
                           "Extslopeself"        = "Conduct slope self-report",
                           "Extslopeteacher"     = "Conduct slope teacher-report",
                           "Emointerceptparent"  = "Emotional intercept parent-report",
                           "Emointerceptself"    = "Emotional intercept self-report",
                           "Emointerceptteacher" = "Emotional intercept teacher-report",
                           "Emoslopeparent"      = "Emotional slope parent-report",
                           "Emoslopeself"        = "Emotional slope self-report"))

# Weighted rA, rC, rE
data <- data_mentalhealth %>%
  mutate(
    Ra_weighted = sqrt(h21) * sqrt(h22) * Ra,
    Rc_weighted = sqrt(c21) * sqrt(c22) * Rc,
    Re_weighted = sqrt(e21) * sqrt(e22) * Re,
    rPh_calc    = Ra_weighted + Rc_weighted + Re_weighted,
    diff        = abs(rPh - rPh_calc)
  )

# Step 1: Mark non-significant components (CI overlapping 0) as NA
# Plot weighted values directly
data_segments <- data %>%
  mutate(
    Ra_height = if_else(Ra.CI.lower > 0 | Ra.CI.upper < 0, Ra_weighted, NA_real_),
    Rc_height = if_else(Rc.CI.lower > 0 | Rc.CI.upper < 0, Rc_weighted, NA_real_),
    Re_height = if_else(Re.CI.lower > 0 | Re.CI.upper < 0, Re_weighted, NA_real_)
  )

# Step 2: Gather into long format
data_longmentalhealth <- data_segments %>%
  gather(key = "Component", value = "Segment_Height", Ra_height, Rc_height, Re_height, na.rm = TRUE) %>%
  mutate(Component = recode(Component, "Ra_height" = "Ra", "Rc_height" = "Rc", "Re_height" = "Re"))

# Step 3: Sign corrections so bars stack in the direction of rPh
data_longmentalhealth <- data_longmentalhealth %>%
  mutate(Segment_Height = if_else(
    Variable %in% c("Emotional slope self-report") & Component == "Ra",
    -Segment_Height, Segment_Height))

data_longmentalhealth <- data_longmentalhealth %>%
  mutate(Segment_Height = if_else(
    Variable %in% c("Emotional intercept self-report") & Component == "Re",
    -Segment_Height, Segment_Height))

data_longmentalhealth <- data_longmentalhealth %>%
  mutate(Segment_Height = if_else(
    Variable %in% c("Conduct slope parent-report") & Component == "Rc",
    -Segment_Height, Segment_Height))

# Step 4: Factor order
desired_order <- c(
  "Conduct intercept parent-report",
  "Conduct intercept self-report",
  "Conduct intercept teacher-report",
  "Conduct slope parent-report",
  "Conduct slope self-report",
  "Conduct slope teacher-report",
  "Emotional intercept parent-report",
  "Emotional intercept self-report",
  "Emotional intercept teacher-report",
  "Emotional slope self-report"
)

data_longmentalhealth$Variable <- factor(data_longmentalhealth$Variable, levels = desired_order)

# Component labels and colours
data_longmentalhealth <- data_longmentalhealth %>%
  mutate(Component = factor(Component,
                            levels = c("Ra", "Rc", "Re"),
                            labels = c("A (genetic)", "C (shared env.)", "E (unique env.)")))

ace_colours_named <- c("A (genetic)"     = "#2166AC",
                       "C (shared env.)" = "#92C5DE",
                       "E (unique env.)" = "#D1E5F0")

# Domain grouping strip
data_longmentalhealth <- data_longmentalhealth %>%
  mutate(Domain = if_else(grepl("^Conduct", Variable), "Conduct problems", "Emotional symptoms"))

# ── Plot ──────────────────────────────────────────────────────────────────────
p <- ggplot(data_longmentalhealth,
            aes(x = Variable, y = Segment_Height, fill = Component)) +

  geom_bar(stat = "identity", position = "stack",
           colour = "white", linewidth = 0.3) +

  coord_flip() +

  facet_grid(Domain ~ ., scales = "free_y", space = "free_y", switch = "y") +

  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4, linetype = "dashed") +

  labs(
    x     = NULL,
    y     = "Contribution to phenotypic correlation",
    fill  = "Variance component",
    title = "Bivariate ACE decomposition of the association between\nchildhood mental health and entry into parenthood by age 30"
  ) +

  scale_fill_manual(values = ace_colours_named) +

  theme_classic(base_size = 12, base_family = "Helvetica") +
  theme(
    axis.text.y        = element_text(size = 10, colour = "grey20", hjust = 1),
    axis.text.x        = element_text(size = 10, colour = "grey20"),
    axis.title.x       = element_text(size = 11, margin = margin(t = 8)),
    axis.line          = element_line(colour = "grey60", linewidth = 0.4),
    axis.ticks         = element_line(colour = "grey60", linewidth = 0.4),
    strip.text.y.left  = element_text(size = 10, face = "bold", angle = 90, colour = "grey20"),
    strip.background   = element_rect(fill = "grey93", colour = NA),
    strip.placement    = "outside",
    legend.position    = "bottom",
    legend.title       = element_text(size = 10, face = "bold"),
    legend.text        = element_text(size = 9),
    legend.key.size    = unit(0.45, "cm"),
    legend.spacing.x   = unit(0.3, "cm"),
    plot.title         = element_text(size = 12, face = "bold", hjust = 0.5,
                                      margin = margin(b = 10), colour = "grey15"),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(0.4, "lines"),
    plot.margin        = margin(10, 15, 10, 10)
  )

print(p)

# ── Save ──────────────────────────────────────────────────────────────────────
ggsave("BivACE-Bar_all.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")

message("Saved: BivACE-Bar_all.png (300 dpi) and BivACE-Bar_all.pdf")


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 2: Full rPh bar with A/C/E shaded within it
# Each bar = rPh (signed); A, C, E shaded where significant; remainder = grey
# Bars point left for negative rPh (e.g. emotional slope self-report)
# ══════════════════════════════════════════════════════════════════════════════

# Build wide data: segment sizes are proportions of |rPh|, then signed by rPh
data_rph <- data %>%
  mutate(
    rPh_sign    = sign(rPh),
    rPh_abs     = abs(rPh),
    # Absolute size of significant components
    Ra_sig      = if_else(Ra.CI.lower > 0 | Ra.CI.upper < 0, abs(Ra_weighted), 0),
    Rc_sig      = if_else(Rc.CI.lower > 0 | Rc.CI.upper < 0, abs(Rc_weighted), 0),
    Re_sig      = if_else(Re.CI.lower > 0 | Re.CI.upper < 0, abs(Re_weighted), 0),
    # Unexplained = remainder of |rPh| (floor at 0)
    Unexplained = pmax(0, rPh_abs - Ra_sig - Rc_sig - Re_sig),
    # Apply sign of rPh so negative-rPh bars point left
    Ra_sig      = rPh_sign * Ra_sig,
    Rc_sig      = rPh_sign * Rc_sig,
    Re_sig      = rPh_sign * Re_sig,
    Unexplained = rPh_sign * Unexplained
  )

# Set factor order
data_rph$Variable <- factor(data_rph$Variable, levels = desired_order)

# Domain strip
data_rph <- data_rph %>%
  mutate(Domain = if_else(grepl("^Conduct", Variable), "Conduct problems", "Emotional symptoms"))

# Gather into long format: A, C, E, Unexplained
data_rph_long <- data_rph %>%
  select(Variable, Domain, rPh_abs, Ra_sig, Rc_sig, Re_sig, Unexplained) %>%
  gather(key = "Component", value = "Value",
         Ra_sig, Rc_sig, Re_sig, Unexplained) %>%
  mutate(Component = recode(Component,
                            "Ra_sig"      = "A (genetic)",
                            "Rc_sig"      = "C (shared env.)",
                            "Re_sig"      = "E (unique env.)",
                            "Unexplained" = "Not decomposed")) %>%
  mutate(Component = factor(Component,
                            levels = c("A (genetic)", "C (shared env.)",
                                       "E (unique env.)", "Not decomposed")))

# Colours: same ACE palette + grey for unexplained
rph_colours <- c("A (genetic)"     = "#2166AC",
                 "C (shared env.)" = "#92C5DE",
                 "E (unique env.)" = "#D1E5F0",
                 "Not decomposed"  = "grey80")

# Plot
p2 <- ggplot(data_rph_long,
             aes(x = Variable, y = Value, fill = Component)) +

  geom_bar(stat = "identity", position = "stack",
           colour = "white", linewidth = 0.3) +

  coord_flip() +

  facet_grid(Domain ~ ., scales = "free_y", space = "free_y", switch = "y") +

  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4, linetype = "dashed") +

  labs(
    x       = NULL,
    y       = expression(italic(r)[Ph] ~ "(phenotypic correlation with entry into parenthood)"),
    fill    = "Variance component",
    title   = "Bivariate ACE decomposition of the association between\nchildhood mental health and entry into parenthood by age 30",
    caption = "Bar length = rPh (signed). Shaded segments show significant A, C, E contributions\n(CI excluding zero). Grey = portion of rPh not attributable to significant components."
  ) +

  scale_fill_manual(values = rph_colours) +

  theme_classic(base_size = 12, base_family = "Helvetica") +
  theme(
    axis.text.y        = element_text(size = 10, colour = "grey20", hjust = 1),
    axis.text.x        = element_text(size = 10, colour = "grey20"),
    axis.title.x       = element_text(size = 11, margin = margin(t = 8)),
    axis.line          = element_line(colour = "grey60", linewidth = 0.4),
    axis.ticks         = element_line(colour = "grey60", linewidth = 0.4),
    strip.text.y.left  = element_text(size = 10, face = "bold", angle = 90, colour = "grey20"),
    strip.background   = element_rect(fill = "grey93", colour = NA),
    strip.placement    = "outside",
    legend.position    = "bottom",
    legend.title       = element_text(size = 10, face = "bold"),
    legend.text        = element_text(size = 9),
    legend.key.size    = unit(0.45, "cm"),
    legend.spacing.x   = unit(0.3, "cm"),
    plot.title         = element_text(size = 12, face = "bold", hjust = 0.5,
                                      margin = margin(b = 10), colour = "grey15"),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(0.4, "lines"),
    plot.margin        = margin(10, 15, 10, 10),
    plot.caption       = element_text(size = 8, colour = "grey40", hjust = 0,
                                      margin = margin(t = 8))
  )

print(p2)

ggsave("BivACE-Bar_rPh-decomposed.png",
       plot   = p2,
       width  = 8,
       height = 6,
       dpi    = 300,
       bg     = "white")

ggsave("BivACE-Bar_rPh-decomposed.pdf",
       plot   = p2,
       width  = 8,
       height = 6,
       device = cairo_pdf)

message("Saved: BivACE-Bar_rPh-decomposed.png and .pdf")


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 3: 100% stacked bar — % of rPh explained by A, C, E
# Each bar = 100% of rPh; segments = % contribution of significant components
# ══════════════════════════════════════════════════════════════════════════════

data_pct <- data %>%
  mutate(
    rPh_abs     = abs(rPh),
    Ra_sig      = if_else(Ra.CI.lower > 0 | Ra.CI.upper < 0, abs(Ra_weighted), 0),
    Rc_sig      = if_else(Rc.CI.lower > 0 | Rc.CI.upper < 0, abs(Rc_weighted), 0),
    Re_sig      = if_else(Re.CI.lower > 0 | Re.CI.upper < 0, abs(Re_weighted), 0),
    # Express each as % of rPh
    Ra_pct      = 100 * Ra_sig / rPh_abs,
    Rc_pct      = 100 * Rc_sig / rPh_abs,
    Re_pct      = 100 * Re_sig / rPh_abs,
    # Remainder
    Unexplained_pct = pmax(0, 100 - Ra_pct - Rc_pct - Re_pct)
  )

data_pct$Variable <- factor(data_pct$Variable, levels = desired_order)

data_pct <- data_pct %>%
  mutate(Domain = if_else(grepl("^Conduct", Variable), "Conduct problems", "Emotional symptoms"))

data_pct_long <- data_pct %>%
  select(Variable, Domain, Ra_pct, Rc_pct, Re_pct, Unexplained_pct) %>%
  gather(key = "Component", value = "Value",
         Ra_pct, Rc_pct, Re_pct, Unexplained_pct) %>%
  mutate(Component = recode(Component,
                            "Ra_pct"          = "A (genetic)",
                            "Rc_pct"          = "C (shared env.)",
                            "Re_pct"          = "E (unique env.)",
                            "Unexplained_pct" = "Not decomposed")) %>%
  mutate(Component = factor(Component,
                            levels = c("A (genetic)", "C (shared env.)",
                                       "E (unique env.)", "Not decomposed")))

p3 <- ggplot(data_pct_long,
             aes(x = Variable, y = Value, fill = Component)) +

  geom_bar(stat = "identity", position = "stack",
           colour = "white", linewidth = 0.3) +

  coord_flip() +

  facet_grid(Domain ~ ., scales = "free_y", space = "free_y", switch = "y") +

  labs(
    x       = NULL,
    y       = "% of phenotypic correlation (rPh) explained",
    fill    = "Variance component",
    title   = "Bivariate ACE decomposition of the association between\nchildhood mental health and entry into parenthood by age 30",
    caption = "Bars represent 100% of rPh. Shaded segments = % explained by significant A, C, E\n(CI excluding zero). Grey = % of rPh not attributable to significant components."
  ) +

  scale_fill_manual(values = rph_colours) +

  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +

  theme_classic(base_size = 12, base_family = "Helvetica") +
  theme(
    axis.text.y        = element_text(size = 10, colour = "grey20", hjust = 1),
    axis.text.x        = element_text(size = 10, colour = "grey20"),
    axis.title.x       = element_text(size = 11, margin = margin(t = 8)),
    axis.line          = element_line(colour = "grey60", linewidth = 0.4),
    axis.ticks         = element_line(colour = "grey60", linewidth = 0.4),
    strip.text.y.left  = element_text(size = 10, face = "bold", angle = 90, colour = "grey20"),
    strip.background   = element_rect(fill = "grey93", colour = NA),
    strip.placement    = "outside",
    legend.position    = "bottom",
    legend.title       = element_text(size = 10, face = "bold"),
    legend.text        = element_text(size = 9),
    legend.key.size    = unit(0.45, "cm"),
    legend.spacing.x   = unit(0.3, "cm"),
    plot.title         = element_text(size = 12, face = "bold", hjust = 0.5,
                                      margin = margin(b = 10), colour = "grey15"),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(0.4, "lines"),
    plot.margin        = margin(10, 15, 10, 10),
    plot.caption       = element_text(size = 8, colour = "grey40", hjust = 0,
                                      margin = margin(t = 8))
  )

print(p3)

ggsave("BivACE-Bar_rPh-pct.png",
       plot   = p3,
       width  = 8,
       height = 6,
       dpi    = 300,
       bg     = "white")

ggsave("BivACE-Bar_rPh-pct.pdf",
       plot   = p3,
       width  = 8,
       height = 6,
       device = cairo_pdf)

message("Saved: BivACE-Bar_rPh-pct.png and .pdf")


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 3: 100% stacked bar — % of rPh explained by A, C, E
# Each bar = 100% of rPh; segments = % contribution of significant components
# ══════════════════════════════════════════════════════════════════════════════

data_pct <- data %>%
  mutate(
    rPh_abs         = abs(rPh),
    Ra_sig          = if_else(Ra.CI.lower > 0 | Ra.CI.upper < 0, abs(Ra_weighted), 0),
    Rc_sig          = if_else(Rc.CI.lower > 0 | Rc.CI.upper < 0, abs(Rc_weighted), 0),
    Re_sig          = if_else(Re.CI.lower > 0 | Re.CI.upper < 0, abs(Re_weighted), 0),
    Ra_pct          = 100 * Ra_sig / rPh_abs,
    Rc_pct          = 100 * Rc_sig / rPh_abs,
    Re_pct          = 100 * Re_sig / rPh_abs,
    Unexplained_pct = pmax(0, 100 - Ra_pct - Rc_pct - Re_pct)
  )

data_pct$Variable <- factor(data_pct$Variable, levels = desired_order)

data_pct <- data_pct %>%
  mutate(Domain = if_else(grepl("^Conduct", Variable), "Conduct problems", "Emotional symptoms"))

data_pct_long <- data_pct %>%
  select(Variable, Domain, Ra_pct, Rc_pct, Re_pct, Unexplained_pct) %>%
  gather(key = "Component", value = "Value",
         Ra_pct, Rc_pct, Re_pct, Unexplained_pct) %>%
  mutate(Component = recode(Component,
                            "Ra_pct"          = "A (genetic)",
                            "Rc_pct"          = "C (shared env.)",
                            "Re_pct"          = "E (unique env.)",
                            "Unexplained_pct" = "Not decomposed")) %>%
  mutate(Component = factor(Component,
                            levels = c("A (genetic)", "C (shared env.)",
                                       "E (unique env.)", "Not decomposed")))

p3 <- ggplot(data_pct_long,
             aes(x = Variable, y = Value, fill = Component)) +

  geom_bar(stat = "identity", position = "stack",
           colour = "white", linewidth = 0.3) +

  coord_flip() +

  facet_grid(Domain ~ ., scales = "free_y", space = "free_y", switch = "y") +

  labs(
    x       = NULL,
    y       = "% of phenotypic correlation (rPh) explained",
    fill    = "Variance component",
    title   = "Bivariate ACE decomposition of the association between\nchildhood mental health and entry into parenthood by age 30",
  ) +

  scale_fill_manual(values = rph_colours) +

  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +

  theme_classic(base_size = 12, base_family = "Helvetica") +
  theme(
    axis.text.y        = element_text(size = 11, colour = "grey20", hjust = 1),
    axis.text.x        = element_text(size = 11, colour = "grey20"),
    axis.title.x       = element_text(size = 12, margin = margin(t = 8)),
    axis.line          = element_line(colour = "grey60", linewidth = 0.4),
    axis.ticks         = element_line(colour = "grey60", linewidth = 0.4),
    strip.text.y.left  = element_text(size = 11, face = "bold", angle = 90, colour = "grey20"),
    strip.background   = element_rect(fill = "grey93", colour = NA),
    strip.placement    = "outside",
    legend.position    = "bottom",
    legend.title       = element_text(size = 10, face = "bold"),
    legend.text        = element_text(size = 9),
    legend.key.size    = unit(0.45, "cm"),
    legend.spacing.x   = unit(0.3, "cm"),
    plot.title         = element_text(size = 15, face = "bold", hjust = 0.5,
                                      margin = margin(b = 10), colour = "grey15"),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(0.5, "lines"),
    plot.margin        = margin(10, 15, 10, 10),
    plot.caption       = element_text(size = 8, colour = "grey40", hjust = 0,
                                      margin = margin(t = 8))
  )

print(p3)

ggsave("BivACE-Bar_rPh-pct.png",
       plot   = p3,
       width  = 10,
       height = 7,
       dpi    = 300,
       bg     = "white")


message("Saved: BivACE-Bar_rPh-pct.png and .pdf")
