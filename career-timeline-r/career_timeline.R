# Career Development Timeline - Andrew Crocker
# HM435 Module 3, Objective 3
# Run: Rscript career_timeline.R
# Output: career_timeline.png

library(ggplot2)
library(ggrepel)
library(scales)

# --- Color Palette (earth tones) ---
col_credential <- "#8B6914"   # dark goldenrod
col_education  <- "#2E6B4E"   # forest green
col_career     <- "#6B3A2E"   # warm brown
col_conditional <- "#7A7A7A"  # gray for conditional items

# --- Position mapping ---
# 2026-2027: full scale (1 unit = 1 year)
# 2027-2030: slightly compressed (0.7 units per year)
# 2030+: heavily compressed (0.4 units per year)
# Breakpoints: 2027.0 = 1.0, 2030.0 = 1.0 + 3*0.7 = 3.1
date_to_pos <- function(d) {
  yr <- as.numeric(format(d, "%Y")) + (as.numeric(format(d, "%j")) - 1) / 365.25
  ifelse(yr <= 2027, yr - 2026,
    ifelse(yr <= 2030, 1.0 + (yr - 2027) * 0.7,
      3.1 + (yr - 2030) * 0.4))
}

# Year tick positions and labels
tick_years <- c(2026, 2027, 2028, 2029, 2030, 2031, 2032, 2033, 2034)
tick_pos <- sapply(as.Date(paste0(tick_years, "-01-01")), date_to_pos)

# --- Milestone Data ---
milestones <- data.frame(
  date = as.Date(c(
    "2026-05-09",   # Fisher BS
    "2026-06-01",   # Texas AHIMA volunteer
    "2026-06-15",   # RHIA exam (early target)
    "2026-07-01",   # Entry-level HIM position
    "2026-08-15",   # RHIA exam (backup)
    "2026-09-01",   # MPH start
    "2027-06-01",   # CCS exam
    "2027-09-01",   # Mid-career HIM role
    "2028-03-01",   # MPH completion
    "2028-06-01",   # Population health data role
    "2028-09-01",   # PhD Epi start (conditional)
    "2029-06-01",   # Senior population health role
    "2031-06-01",   # PhD completion (conditional)
    "2032-06-01",   # Epidemiologist / senior data role
    "2034-01-01"    # HIM-Epi leadership
  )),
  label = c(
    "Fisher College BS\nCompleted",
    "Texas AHIMA\nVolunteer Role",
    "RHIA Exam\n(Early Target)",
    "Entry-Level\nHIM Position",
    "RHIA Exam\n(Backup Window)",
    "MPH Begins\nTexas A&M",
    "CCS Exam",
    "Mid-Career HIM Role\n(Revenue Integrity /\nCoding Management)",
    "MPH Completed\nTexas A&M",
    "Population Health\nData Role",
    "PhD Epidemiology\nTexas A&M (Conditional)",
    "Senior Population\nHealth Analyst",
    "PhD Completed\n(Conditional)",
    "Epidemiologist /\nHealth Data Lead",
    "HIM-Epi\nLeadership Role"
  ),
  category = c(
    "Education", "Career", "Credential", "Career", "Credential", "Education",
    "Credential", "Career",
    "Education", "Career", "Education",
    "Career",
    "Education", "Career", "Career"
  ),
  conditional = c(
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
    FALSE, FALSE,
    FALSE, FALSE, TRUE,
    FALSE,
    TRUE, FALSE, FALSE
  ),
  nudge = c(
    2.0, 0.9, 1.4, -1.6, -0.9, 1.8,
    -1.0, -1.6,
    1.6, -1.0, 1.0,
    -1.3,
    1.3, -1.3, 1.3
  ),
  stringsAsFactors = FALSE
)

# Compute positions
milestones$xpos <- date_to_pos(milestones$date)

# Assign colors based on category and conditional status
milestones$color <- ifelse(milestones$conditional, col_conditional,
  ifelse(milestones$category == "Credential", col_credential,
    ifelse(milestones$category == "Education", col_education, col_career)))

milestones$linetype <- ifelse(milestones$conditional, "dashed", "solid")

# --- Build Plot ---
p <- ggplot(milestones, aes(x = xpos, y = 0)) +

  # Horizontal axis line
  geom_hline(yintercept = 0, color = "#4A4A4A", linewidth = 0.6) +

  # Vertical connector lines from axis to label
  geom_segment(aes(x = xpos, xend = xpos, y = 0, yend = nudge * 0.85),
    color = milestones$color,
    linetype = milestones$linetype,
    linewidth = 0.4) +

  # Points on the axis
  geom_point(aes(shape = factor(conditional)),
    color = milestones$color,
    size = 2.5,
    stroke = 0.9) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 1), guide = "none") +

  # Labels
  geom_label(aes(y = nudge, label = label),
    fill = "white",
    color = milestones$color,
    size = 2.0,
    fontface = ifelse(milestones$conditional, "italic", "bold"),
    label.size = 0.2,
    label.r = unit(0.1, "lines"),
    label.padding = unit(0.15, "lines"),
    lineheight = 0.85,
    family = "sans") +

  # Year tick marks and labels
  scale_x_continuous(
    breaks = tick_pos,
    labels = tick_years,
    expand = c(0.03, 0.05)) +

  # Break indicator between 2030 and 2031
  annotate("text", x = 3.25, y = 0.0, label = "//",
    size = 3.5, color = "#4A4A4A", fontface = "bold", family = "sans") +

  # Legend at bottom
  annotate("point", x = tick_pos[1] + 0.1, y = -2.3, color = col_credential, size = 2) +
  annotate("text", x = tick_pos[1] + 0.2, y = -2.3, label = "Credential",
    color = col_credential, size = 2.3, fontface = "bold", hjust = 0, family = "sans") +
  annotate("point", x = tick_pos[2] + 0.1, y = -2.3, color = col_education, size = 2) +
  annotate("text", x = tick_pos[2] + 0.2, y = -2.3, label = "Education",
    color = col_education, size = 2.3, fontface = "bold", hjust = 0, family = "sans") +
  annotate("point", x = tick_pos[3] + 0.1, y = -2.3, color = col_career, size = 2) +
  annotate("text", x = tick_pos[3] + 0.2, y = -2.3, label = "Career",
    color = col_career, size = 2.3, fontface = "bold", hjust = 0, family = "sans") +
  annotate("point", x = tick_pos[4] + 0.1, y = -2.3, color = col_conditional, shape = 1, size = 2, stroke = 0.9) +
  annotate("text", x = tick_pos[4] + 0.2, y = -2.3, label = "Conditional",
    color = col_conditional, size = 2.3, fontface = "italic", hjust = 0, family = "sans") +

  # Theme
  labs(title = "Professional Development Timeline",
       subtitle = "Andrew Crocker  |  HIM Career Path  |  2026\u20132034") +
  theme_void(base_family = "sans") +
  theme(
    plot.title = element_text(size = 13, face = "bold", color = "#2A2A2A",
      hjust = 0.5, margin = margin(b = 3)),
    plot.subtitle = element_text(size = 9, color = "#5A5A5A",
      hjust = 0.5, margin = margin(b = 10)),
    axis.text.x = element_text(size = 8, color = "#4A4A4A", face = "bold",
      margin = margin(t = 6)),
    plot.margin = margin(t = 15, r = 15, b = 15, l = 15),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  coord_cartesian(ylim = c(-2.7, 2.4))

# --- Save ---
ggsave("career_timeline.png", plot = p, width = 10, height = 7.5, dpi = 300, bg = "white")

cat("Saved: career_timeline.png\n")
cat("Dimensions: 10 x 7.5 inches at 300 DPI (landscape letter)\n")
