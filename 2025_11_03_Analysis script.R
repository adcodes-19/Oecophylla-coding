# ============================================================
# Trajectories of Cooperative Transport in O. smaragdina
# ============================================================

# --- Load necessary libraries ---
library(ggplot2)   # for plotting
library(dplyr)     # for data manipulation

# ============================================================
# 1️⃣ LOAD DATA (with working directory + filename)
# ============================================================

# Set your working directory — ⚠️ change this to your folder path
setwd("/Users/anoushkadasgupta/Documents/ASU/Research/Oecophylla work/Townsville 2024 Data/Analysis/tree 6")

# Specify which file to load
filename <- "tree 6 Coordinates.csv"

# Load the CSV
data <- read.csv(filename, header = TRUE)

# ============================================================
# 2️⃣ CLEAN, SWAP, AND NORMALIZE COORDINATES
# ============================================================

data <- data %>%
  mutate(
    Trial.No = as.factor(Trial.No),
    Food = factor(Food, levels = c(1, 2), labels = c("Mealworm", "Cricket"))
  ) %>%
  rename(X_raw = X, Y_raw = Y) %>%
  mutate(
    X = Y_raw,
    Y = X_raw
  ) %>%
  group_by(Trial.No) %>%
  mutate(
    X_norm = -(X - first(X)),    # ← UPDATED: Added negative sign for horizontal flip
    Y_norm = Y - first(Y)
  ) %>%
  ungroup()

# Remove rows with NA values
data <- na.omit(data)

# ============================================================
# 3️⃣ FIND FINAL Y POSITION (END OF EACH TRAJECTORY)
# ============================================================

final_Ys <- data %>%
  group_by(Trial.No) %>%
  slice_tail(n = 1) %>%
  select(Trial.No, Trajectory.point, Y_norm) %>%
  ungroup()

print(final_Ys)

# ============================================================
# 4️⃣ FIND GLOBAL MINIMUM (BY ABSOLUTE VALUE)
# ============================================================

global_min_Y <- min(abs(final_Ys$Y_norm))
cat("\nGlobal minimum absolute Y_norm across all trajectories:", global_min_Y, "\n\n")

# ============================================================
# 5️⃣ TRUNCATE TRAJECTORIES AT THE GLOBAL BOUNDARY
# ============================================================

data_trunc <- data %>%
  group_by(Trial.No) %>%
  arrange(Trajectory.point) %>%
  filter(abs(Y_norm) <= global_min_Y) %>%
  ungroup()

# ============================================================
# 6️⃣ FIND THE NEW ENDPOINTS (AFTER TRUNCATION)
# ============================================================

ends <- data_trunc %>%
  group_by(Trial.No) %>%
  slice_tail(n = 1) %>%
  ungroup()

# ============================================================
# 7️⃣ PRINT SUMMARY OF WHERE TRAJECTORIES WERE TRUNCATED
# ============================================================

truncation_summary <- ends %>%
  select(Trial.No, Trajectory.point, Y_norm)

cat("🔹 Truncation Summary (values where each trial was cut off):\n")
print(truncation_summary)

# ============================================================
# 8️⃣ DEFINE COLORS AND LINE STYLES
# ============================================================

color_palette <- c("#0072B2", "#E69F00", "#009E73",
                   "#D55E00", "#CC79A7", "#56B4E9")


# ============================================================
# 9️⃣ PLOT THE TRAJECTORIES - Flipped vertically on axis
# ============================================================

p_all <- ggplot() +
  geom_path(
    data = data_trunc,
    aes(x = X_norm, y = -Y_norm, color = Trial.No, linetype = Food),
    linewidth = 0.9,
    lineend = "round"
  ) +
  # Outer circle (larger, filled)
  geom_point(
    data = ends,
    aes(x = X_norm, y = -Y_norm, color = Trial.No, shape = "Endpoint"),  # Added shape aesthetic
    size = 2,       # Outer circle size
    fill = "white", # White center
    stroke = 2      # Border thickness
  ) +
  scale_color_manual(values = color_palette) +
  scale_linetype_manual(values = c("solid", "33")) +
  scale_shape_manual(
    name = "",  # Empty name so it appears as a separate legend item
    values = c("Endpoint" = 21),  # Shape 21 is circle with border
    labels = c("End point of transport")
  ) +
  guides(
    color = guide_legend(order = 1, ncol = 1),   # 👈 one column (stacked vertically)
    linetype = guide_legend(order = 2),
    shape = guide_legend(
      order = 3,
      override.aes = list(
        size = 2,
        fill = "white",
        stroke = 2,
        color = "black"
      )
    )
  ) +
  coord_fixed() +
  labs(
    #title = expression(paste("Trajectories of Cooperative Transport in ", italic("O. smaragdina"))),
    x = "Horizontal displacement (normalized, cm)",
    y = "Vertical displacement (normalized, cm)",
    color = "Trial No",
    linetype = "Food Type"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    axis.text.x = element_text(size = 15, face = "bold"),  # ⬅ control label font
    legend.position = "none"
  )


  #theme_minimal(base_size = 12) +
  #theme(
  #  plot.title = element_text(hjust = 0.5, face = "bold"),
   # legend.position = "right",
    #legend.box = "vertical",      # stack legend groups vertically
    #legend.direction = "vertical", # each item listed vertically
    #legend.background = element_blank(),   # ✅ removes grey box
    #legend.key = element_blank()     
  #)

  

p_all

# ============================================================
# 💾 SAVE THE MAIN TRAJECTORIES PLOT AS A PDF
# ============================================================

# Save the main plot from section 9
ggsave(
  filename = "tree6_Trajectories.pdf",
  plot = p_all,
  width = 14,
  height = 8,
  dpi = 300,
  device = "pdf"
)

cat("\n✅ Main trajectories figure saved successfully as: tree6_trajectories.pdf\n📁 Location:", getwd(), "\n\n")

# ============================================================
# 🔟 CREATING INDIVIDUAL TRAJECTORY PLOTS
# ============================================================

library(patchwork)

# --- 0) Prepare: get trial levels and map colors ---
trial_levels <- sort(unique(as.character(data_trunc$Trial.No)))

# Create named color vector that maps each trial to its color from section 9
color_vec <- color_palette[seq_len(length(trial_levels))]
names(color_vec) <- trial_levels

# Define linetype mapping (solid for Mealworm, dashed for Cricket)
linetype_vec <- c("Mealworm" = "solid", "Cricket" = "33")

# --- 1) Compute common axis limits for consistency ---
x_range <- range(data_trunc$X_norm, na.rm = TRUE)
y_range <- range(-data_trunc$Y_norm, na.rm = TRUE)

x_pad <- diff(x_range) * 0.08
y_pad <- diff(y_range) * 0.08

x_limits <- c(x_range[1] - x_pad, x_range[2] + x_pad)
y_limits <- c(y_range[1] - y_pad, y_range[2] + y_pad)

#Make Individual plots
make_trial_plot <- function(trial_id) {
  # Filter data for this specific trial only
  trial_data <- data_trunc %>% filter(Trial.No == trial_id)
  trial_end  <- ends %>% filter(Trial.No == trial_id)
  
  # Get the specific color for this trial from the color mapping
  trial_color <- color_vec[as.character(trial_id)]
  
  # Get the food type for this trial to determine linetype
  trial_food <- unique(trial_data$Food)[1]
  trial_linetype <- linetype_vec[as.character(trial_food)]
  
  # Create the plot
  ggplot() +
    geom_path(
      data = trial_data,
      aes(x = X_norm, y = -Y_norm),
      color = trial_color,
      linetype = trial_linetype,
      linewidth = 0.9,
      lineend = "round"
    ) +
    geom_point(
      data = trial_end,
      aes(x = X_norm, y = -Y_norm),
      color = trial_color,
      shape = 21,
      size = 2,
      fill = "white",
      stroke = 2
    ) +
    coord_fixed(xlim = x_limits, ylim = y_limits) +
    labs(
      title = paste("Trial", trial_id)
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title  = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.margin = margin(10, 5, 5, 10),
      axis.title  = element_blank(),              # remove axis titles
      axis.text   = element_text(size = 10),      # keep tick labels
      axis.ticks  = element_line(linewidth = 0.3) # keep tick marks
    )
}
# --- 3) Generate all individual plots ---
individual_plots <- lapply(trial_levels, make_trial_plot)

# --- 4) Display each plot separately ---
# You can display them one at a time, or arrange them in a grid

# Option A: Display all plots in a 2x3 grid
grid_layout <- (individual_plots[[1]] + individual_plots[[2]] + individual_plots[[3]]) /
  (individual_plots[[4]] + individual_plots[[5]] + individual_plots[[6]])

grid_layout


# Option B: If you want to view them individually, uncomment these:
# individual_plots[[1]]  # Trial 1
# individual_plots[[2]]  # Trial 2
# individual_plots[[3]]  # Trial 3
# individual_plots[[4]]  # Trial 4
# individual_plots[[5]]  # Trial 5
# individual_plots[[6]]  # Trial 6

# ============================================================
# 💾 SAVE THE INDIVIDUAL TRIALS GRID AS A PDF
# ============================================================

# Save the 2x3 grid of individual trial plots
ggsave(
  filename = "tree6_Ind.Trials.pdf",
  plot = grid_layout,
  width = 14,    # wide format to fit 3 plots across
  height = 8,    # height for 2 rows of plots
  dpi = 300,
  device = "pdf"
)

cat("\n✅ Individual trials figure saved successfully as: tree6_Ind.Trials.pdf\n📁 Location:", getwd(), "\n")


################################################
################################################

# ============================================================
# 📊 CALCULATE TORTUOSITY FOR EACH TRAJECTORY
# ============================================================

# Tortuosity = Actual path length / Straight-line distance
# Values close to 1 = straight path
# Values > 1 = more tortuous/winding path

cat("\n", strrep("=", 60), "\n")
cat("📊 CALCULATING TORTUOSITY...\n")
cat(strrep("=", 60), "\n\n")

# STEP 1: Calculate segment lengths for each trajectory
cat("🔍 STEP 1: Calculating segment lengths between consecutive points\n\n")

segment_data <- data_trunc %>%
  group_by(Trial.No, Food) %>%
  arrange(Trajectory.point) %>%
  mutate(
    # Get previous coordinates
    X_prev = lag(X_norm),
    Y_prev = lag(Y_norm),
    
    # Calculate differences
    delta_X = X_norm - X_prev,
    delta_Y = Y_norm - Y_prev,
    
    # Calculate segment length using Pythagorean theorem
    segment_length = sqrt(delta_X^2 + delta_Y^2)
  ) %>%
  ungroup()

# Show sample calculations for each trial (first 5 points)
cat("Sample calculations (first 5 points of each trial):\n")
for (trial in sort(unique(segment_data$Trial.No))) {
  cat("\n--- Trial", as.character(trial), "---\n")
  trial_sample <- segment_data %>%
    filter(Trial.No == trial) %>%
    select(Trajectory.point, X_norm, Y_norm, X_prev, Y_prev, 
           delta_X, delta_Y, segment_length) %>%
    head(5)
  print(as.data.frame(trial_sample), row.names = FALSE)
}

# STEP 2: Calculate path length (sum of all segments)
cat("\n\n🔍 STEP 2: Calculating total path length (sum of all segments)\n\n")

path_calculations <- segment_data %>%
  group_by(Trial.No, Food) %>%
  summarise(
    num_points = n(),
    num_segments = sum(!is.na(segment_length)),
    path_length = sum(segment_length, na.rm = TRUE),
    .groups = "drop"
  )

cat("Path length calculations:\n")
print(as.data.frame(path_calculations), row.names = FALSE)

# STEP 3: Calculate straight-line distance
cat("\n\n🔍 STEP 3: Calculating straight-line distance (start to end)\n\n")

straight_calculations <- segment_data %>%
  group_by(Trial.No, Food) %>%
  summarise(
    X_start = first(X_norm),
    Y_start = first(Y_norm),
    X_end = last(X_norm),
    Y_end = last(Y_norm),
    delta_X_total = X_end - X_start,
    delta_Y_total = Y_end - Y_start,
    straight_distance = sqrt(delta_X_total^2 + delta_Y_total^2),
    .groups = "drop"
  )

cat("Straight-line distance calculations:\n")
print(as.data.frame(straight_calculations), row.names = FALSE)

# STEP 4: Calculate tortuosity
cat("\n\n🔍 STEP 4: Calculating tortuosity (path_length / straight_distance)\n\n")

tortuosity_data <- path_calculations %>%
  left_join(straight_calculations %>% select(Trial.No, straight_distance), 
            by = "Trial.No") %>%
  mutate(
    tortuosity = path_length / straight_distance
  )

cat("Final tortuosity calculations:\n")
tortuosity_detailed <- tortuosity_data %>%
  mutate(
    `Trial` = as.character(Trial.No),
    `Food` = as.character(Food),
    `Path Length` = round(path_length, 3),
    `Straight Dist` = round(straight_distance, 3),
    `Tortuosity` = round(tortuosity, 4),
    `Formula Check` = paste0(round(path_length, 2), " / ", 
                             round(straight_distance, 2), " = ", 
                             round(tortuosity, 4))
  ) %>%
  select(Trial, Food, `Path Length`, `Straight Dist`, Tortuosity, `Formula Check`)

print(as.data.frame(tortuosity_detailed), row.names = FALSE)

# Create formatted table for display and export
tortuosity_table <- tortuosity_data %>%
  mutate(
    `Trial No` = as.character(Trial.No),
    `Food Type` = as.character(Food),
    `Path Length (cm)` = round(path_length, 2),
    `Straight Distance (cm)` = round(straight_distance, 2),
    `Tortuosity of Path` = round(tortuosity, 3)
  ) %>%
  select(`Trial No`, `Food Type`, `Path Length (cm)`, `Straight Distance (cm)`, `Tortuosity of Path`)

# Display the tortuosity table
cat("📋 Tortuosity Results:\n")
cat("(Tortuosity = Path Length / Straight-line Distance)\n")
cat("Values close to 1.0 = straight path\n")
cat("Higher values = more winding/tortuous path\n\n")
print(tortuosity_table, n = Inf)

# ============================================================
# 💾 SAVE TORTUOSITY TABLE AS CSV
# ============================================================

# Create filename with tree number
tortuosity_filename <- "Tortuosity data_tree 6.csv"

# Save the table
write.csv(tortuosity_table, 
          file = tortuosity_filename, 
          row.names = FALSE)

cat("\n✅ Tortuosity data saved successfully as:", tortuosity_filename, "\n")
cat("📁 Location:", getwd(), "\n")

# ============================================================
# ANALYSIS OF TORTUOSITY
# ============================================================

tor_total_data <- read.csv("Tortuosity Col 1-6.csv", header = TRUE)

#Subsetting for mealworm and cricket
mealworm.tor <- tor_total_data$Tortuosity[tor_total_data$Food.Type == "Mealworm"]
mealworm.tor

cricket.tor <- tor_total_data$Tortuosity[tor_total_data$Food.Type == "Cricket"]
cricket.tor

#Normality plots
qqnorm (mealworm.tor) #Right skewed
qqnorm (cricket.tor) #Right skewed

#Shapiro Wilk test
shapiro.test(mealworm.tor) #W = 0.88187, p-value = 0.02807 , Null hypothesis rejected, Not normally distributed
shapiro.test(cricket.tor) #W = 0.77216, p-value = 0.0006304, Null hypothesis rejected, Not normally distributed

log_traj_sd <- tapply(tor_total_data$Tortuosity.of.Path, tor_total_data$Food.Type, sd)
log_traj_sd # Cricket=0.2470465, Mealworm= 0.3638795 

library(car)

leveneTest(Tortuosity ~ Food.Type, data = tor_total_data)

#Log transforming the data

tor_total_data$log_tor <- log(tor_total_data$Tortuosity)

log_meal <- tor_total_data$log_tor [tor_total_data$Food.Type == "Mealworm"]
log_meal

log_crick <- tor_total_data$log_tor [tor_total_data$Food.Type == "Cricket"]
log_crick

qqnorm (log_meal)
qqnorm (log_crick)

shapiro.test(log_meal) #W = 0.96365, p-value = 0.6734, Fail to reject null hypothesis - Normally distributed
shapiro.test(log_crick) #W = 0.85575, p-value = 0.01045, Reject null hypothesis, not normally distributed

log_traj_sd <- tapply(tor_total_data$log_tor, tor_total_data$Food.Type, sd)
log_traj_sd # Cricket=0.2470465, Mealworm= 0.3638795 

leveneTest(log_tor ~ Food.Type, data = tor_total_data) # p-value is 0.1254, fail to reject the null hypothesis that the variables have equal variance

#Cannot do a t-test, hence must do Mann-Whitney test


result <-wilcox.test(mealworm.tor, cricket.tor)
result #W = 262, p-value = 0.001122. Reject null hypothesis, therefore, there is a significant difference 
p_val <- result$p.value
p_val

# ============================================================
# 🌟 Boxplot + significance, with y=1 dashed line & swapped colors
# ============================================================

# ============================================================
# 🌟 Boxplot + significance, with y starting at 0, dashed line at y=1,
# and swapped colors (Cricket = blue, Mealworm = orange)
# ============================================================

# ---- One-shot boxplot (single bracket; clears old page if needed) ----
# If your plotting device is "stuck", uncomment once:
# dev.off()

# Optional: define p_val if it doesn't exist
if (!exists("p_val")) p_val <- 0.0011

# --- Colors: Cricket = blue, Mealworm = orange (swapped) ---
cols_named  <- c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")
food_levels <- levels(factor(tor_total_data$Food.Type))
cols_use    <- cols_named[food_levels]

# --- Compute y-top & bracket from actual data (includes outliers) ---
y_max_obs   <- max(tor_total_data$Tortuosity, na.rm = TRUE)

bracket_gap <- 0.45   # vertical gap between top point and bracket (in y-units)
top_margin  <- 0.6  # headroom above the bracket for asterisk/air

# Bracket height and tiny tick drop
y_pos  <- y_max_obs + bracket_gap
y_tick <- y_pos - 0.12

# Axis top: round up to next 0.5 so ticks stay 0, 0.5, 1, ...
ylim_top <- max(4.5, ceiling((y_pos + top_margin) / 0.5) * 0.5)
ylim_use <- c(0, 5.5)

# --- Draw boxplot (custom 0.5-step y-axis) ---
boxplot(
  Tortuosity ~ Food.Type,
  data = tor_total_data,
  col  = cols_use,
  ylab = "Tortuosity of path",
  xlab = "Food type",
  ylim = ylim_use,
  yaxt = "n",                 # we'll add the y-axis ticks manually
  cex.axis = 1.3, cex.lab = 1.5, lwd = 1.2
)
axis(2, at = seq(0, ylim_top, by = 0.5), las = 1, cex.axis = 1.2)

# --- Dashed reference line at T = 1 + label (adjust x/y as you like) ---
abline(h = 1, lty = 2, lwd = 1.2, col = "black")
text(x = 1.95, y = 0.75, labels = "Straight line T = 1",
     pos = 4, cex = 1.1, font = 2)

# --- Significance symbol from your p-value ---
asterisk <- if (p_val < 0.001) "***" else if (p_val < 0.01) "**" else if (p_val < 0.05) "*" else "ns"

# --- Single bracket above all points ---
old_par <- par(xpd = NA)   # allow drawing slightly outside plot region
segments(1, y_pos, 2, y_pos, lwd = 1.2)   # horizontal bar
segments(1, y_pos, 1, y_tick, lwd = 1.2)  # left tick
segments(2, y_pos, 2, y_tick, lwd = 1.2)  # right tick
text(1.5, y_pos + 0.15, labels = asterisk, cex = 2, font = 2)
par(old_par)

# ============================================================
# 📈 Mean ± 95% CI plot (with raw points + Wilcoxon asterisk)
# ============================================================

cols <- c("Mealworm" = "#0072B2", "Cricket" = "#E69F00")

#Subsetting the data
mealworm.tor <- tor_total_data$Tortuosity [tor_total_data$Food.Type == "Mealworm"]
mealworm.tor

cricket.tor <- tor_total_data$Tortuosity [tor_total_data$Food.Type == "Cricket"]
cricket.tor

#No of values in vectors
n_meal <-length(mealworm.tor)
n_mealn_crick <-length(cricket.tor)

#Mean values
mean_meal <- mean(mealworm.tor)
mean_crick<- mean(cricket.tor)

#Estimate variance 
var_meal <- var(mealworm.tor)
var_crick <- var(cricket.tor)

#Estimate Std Dev 
sd_meal <-sd (mealworm.tor)
sd_crick <-sd (cricket.tor)

#Standard error 
se_meal <-sd_meal/sqrt(n_meal)
se_crick <- sd_crick/sqrt (n_crick)

#tcrit values -The positive t.0.95 would be represented by the 0.975 quantile of t
tcrit_meal <- qt (0.975, n_meal -1)
tcrit_crick <-qt (0.975, n_meal -1)

#Half CI of the mean tortuosity
half.lim_meal <-tcrit_meal * se_meal
half.lim_crick <- tcrit_crick * se_crick

#Calculate upper and lower CI of tortuosity
uCI_meal <- mean_meal + half.lim_meal
lCI_meal <- mean_meal - half.lim_meal
uCI_meal
lCI_meal
#CI_Mealworm is [ 1.787452,2.66677 ]

uCI_crick <- mean_crick +half.lim_crick
lCI_crick <- mean_crick -half.lim_crick
uCI_crick
lCI_crick
#CI_Cricket is [ 1.267895, 1.691883 ]

#Create table 
group_stats <- data.frame(
  Food.Type = c("Mealworm", "Cricket"),
  n = c(n_meal, n_crick),
  Mean = c(mean_meal, mean_crick),
  Lower_95_CI = c(lCI_meal, lCI_crick),
  Upper_95_CI = c(uCI_meal,uCI_crick)
)
group_stats

#Plot CIs

# Set up colors
cols <- c("Mealworm" = "#0072B2", "Cricket" = "#E69F00")  # color-blind friendly

# Y-range with a little extra space for the asterisk
y_min <- min(group_stats$Lower_95_CI)
y_max <- max(group_stats$Upper_95_CI)
yr <- y_max - y_min
ylim_use <- c(1, y_max + 0.2 * (y_max - 1))

# Blank plot
plot(NA, xlim = c(0.5, 2.5), ylim = ylim_use, xaxt = "n",
     xlab = "Food type", ylab = "Tortuosity of path",
     cex.lab = 1.4, cex.axis = 1.2)
axis(1, at = 1:2, labels = group_stats$Food.Type, cex.axis = 1.3)
title(main = "Mean tortuosity (95% CI) by food type", cex.main = 1.4)

# Draw CI bars and mean points
for (i in 1:2) {
  with(group_stats[i, ],
       {
         segments(i, Lower_95_CI, i, Upper_95_CI, col = cols[Food.Type], lwd = 2)
         arrows(i, Lower_95_CI, i, Upper_95_CI, angle = 90, code = 3,
                length = 0.05, col = cols[Food.Type], lwd = 2)
         points(i, Mean, pch = 21, bg = "white", col = cols[Food.Type],
                cex = 2, lwd = 2)
       })
}

# Add sample size under each point
text(1:2, y_min - 0.05*yr, labels = paste0("n = ", group_stats$n), cex = 1.1)

# --- Add significance asterisk if needed ---
# --- Add significance asterisk if needed ---
asterisk <- if (p_val < 0.001) {
  "***"
} else if (p_val < 0.01) {
  "**"
} else if (p_val < 0.05) {
  "*"
} else {
  "ns"
}

y_pos  <- y_max + 0.08 * yr
y_tick <- y_pos - 0.03 * yr

op <- par(xpd = NA)
segments(1, y_pos, 2, y_pos, lwd = 1.3)
segments(1, y_pos, 1, y_tick, lwd = 1.3)
segments(2, y_pos, 2, y_tick, lwd = 1.3)
text(1.5, y_pos + 0.04*yr, labels = asterisk, cex = 2, font = 2)
par(op)

# Draw dashed reference line at y = 1
if (!exists("label_added") || !label_added) {
  abline(h = 1, lty = 2, lwd = 1.5, col = "black")
  text(2, 1.05, "Straight line path", pos = 4,
       cex = 1.1, font = 1.75, col = "black")
  label_added <- TRUE
}

#To test significance of difference from '1'
wilcox.test(mealworm.tor, mu = 1)
wilcox.test(cricket.tor, mu = 1)

mealworm.tor
cricket.tor
# ============================================================
# 🧮 LINEAR MIXED MODELS: TORTUOSITY ANALYSIS
# ============================================================
install.packages("lme4")
install.packages("MuMIn")
# Ensure consistent handling of missing data
options(na.action = "na.fail")

# Fit your global model
library(lme4)
library(MuMIn)

str(tor_total_data)

# 1) Coerce grouping/categorical variables to factors
tor_total_data$Colony.No <- factor(tor_total_data$Colony.No)
tor_total_data$Tree.No   <- factor(tor_total_data$Tree.No)
tor_total_data$Trial.No  <- factor(tor_total_data$Trial.No)  # only if you later need it
tor_total_data$Food.Type <- factor(tor_total_data$Food.Type) # "Mealworm"/"Cricket"
tor_total_data$Tree.Type <- factor(tor_total_data$Tree.Type) # "I"/"Y"

# (Optional) To specifically set reference levels of model (which one is the baseline for reference)
#tor_total_data$Food.Type <- relevel(tor_total_data$Food.Type, ref = "Cricket")
#tor_total_data$Tree.Type <- relevel(tor_total_data$Tree.Type, ref = "Y")


# 2) Fit the model: fixed = Food.Type + Weight + Length + Tree.Type
#    random = Colony + Tree nested in Colony
options(na.action = "na.fail")  # helps if you plan to use MuMIn::dredge()
global_model <- lmer(
  Tortuosity ~ Food.Type*Weight*Length*Tree.Type + (1 |Colony.No/Tree.No),
  data = tor_total_data,
  REML = FALSE   # switch back to REML for final estimates
)

global_model
summary(global_model)

# The model tried to estimate two random intercepts: One for each colony and One for each tree (nested inside a colony). But in the data there’s no detectable extra variability among trees once colony is included (or you may not have enough data per tree to estimate it). Hence, the boundary (singular) fit warning.


# Run dredge safely
model_set <- dredge(global_model)


# See summary table of all models ranked by AICc
model_table <- as.data.frame(model_set)
model_table

# Save it as a CSV file
write.csv(model_table,
          file = "List of GLMMs2.csv",
          row.names = FALSE)
# Save the table
write.csv(model_table, 
          file = "List of GLMMs2.csv", 
          row.names = FALSE)

cat("\n✅ Tortuosity data saved successfully as:", tortuosity_filename, "\n")
cat("📁 Location:", getwd(), "\n")


# Extract the best model object
best.model <- get.models(model_set, subset = 1)[[1]]
best.model
# Or, if you want the model with delta == 0:
#best.model2 <- get.models(model_set, subset = delta == 0)[[1]]
#best.model2

# Extract best model(s)
install.packages("lmerTest")
library(lmerTest)


best_model_refit <- lmer(
  Tortuosity ~ Food.Type + Length + (1 | Colony.No) + Food.Type:Length,
  data = tor_total_data,
  REML = TRUE
)

summary(best_model_refit)
formula (best_model_refit)



install.packages("ggeffects")

install.packages("glmmTMB")
library(glmmTMB)

# Invert tortuosity (or just calculate it again swapping numerator and denominator)

Straightness <- 1 / tor_total_data$Tortuosity
Straightness

beta_model <- glmmTMB(Straightness ~ Food.Type*Length+ (1 |Colony.No),
                 family = beta_family(link = "logit"),
                 data = tor_total_data)
summary(beta_model)
beta_model_set <- dredge(beta_model)
beta_model_set


library(MuMIn)
avg_model <- model.avg(beta_model_set, subset = delta < 2)
summary(avg_model)

# See summary table of all models ranked by AICc
beta_model_table <- as.data.frame(beta_model_set)
beta_model_table

# Save it as a CSV file
write.csv(beta_model_table,
          file = "List of GLMMs2.csv",
          row.names = FALSE)
# Save the table
write.csv(beta_model_table, 
          file = "List of GLMMs2.csv", 
          row.names = FALSE)


gamma_model <- glmmTMB(Tortuosity ~ Food.Type * Length + (1|Colony.No),
                       family = Gamma(link = "log"),
                       data = tor_total_data)

gamma_model


library(ggeffects)
library(ggplot2)



# Generate predicted effects for all fixed effects
preds <- ggpredict(best_model, terms = c( "Food.Type"))

head(preds)

library(ggplot2)

#pred_df <- as.data.frame(preds)  # make sure it's a plain data.frame

#ggplot(pred_df,
  #     aes(x = x, y = predicted,
   #        color = factor(x, levels = c("Cricket","Mealworm")))) +
#  geom_point(size = 3) +
 # geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
  #              width = 0.1, 
   #             linewidth = 1.2) +
  # UNNAMED vector → mapped by order of levels above
  #scale_color_manual(values = c("#E69F00", "#0072B2")) +
  #theme_minimal(base_size = 14) +
  #labs(title = "Predicted effects from mixed-effects model",
  #     x = "Food Type", y = "Predicted Tortuosity") +
  #theme_minimal(base_size = 25) +
  #theme(
  #  axis.text.x = element_text(size = 20, face = "bold"),  # ⬅ control label font
   # legend.position = "none"
  #)''
  
  #theme(legend.position = "none")


library(ggplot2)

# Convert to data frame if needed
pred_df <- as.data.frame(preds)

# ----- 1️⃣  Get p-value from model -----
p_val_model <- summary(best_model)$coefficients["Food.TypeMealworm", "Pr(>|t|)"]
p_val_model

# ----- 3️⃣  Define y-position for the annotation -----
y_max <- max(pred_df$conf.high)
y_min <- min(pred_df$conf.low)
yr <- y_max - y_min
y_bar <- y_max + 0.08 * yr     # horizontal line (bracket)
y_label <- y_bar + 0.05 * yr   # text position above bracket

# ----- 4️⃣  Build the plot -----
t

#To plot GLMM with the whole spread of points 
#library(ggplot2)
#ggplot() +
 # geom_jitter(data = tor_total_data,
  #            aes(x = Food.Type, y = Tortuosity.of.Path, color = Food.Type),
   #           width = 0.1, alpha = 0.6) +
  #geom_point(data = preds,
   #          aes(x = x, y = predicted, color = x),
    #         size = 3) +
  #geom_errorbar(data = preds,
   #             aes(x = x, ymin = conf.low, ymax = conf.high, color = x),
    #            width = 0.05) +
  #theme_minimal(base_size = 14) +
  #scale_color_manual(values = c("#E69F00", "#0072B2")) +
  #labs(y = "Tortuosity", x = "Food Type",
   #    title = "Observed and model-predicted tortuosity")

############################
#WITH LATEST MODEL - USING FOOD TYPE AND LENGTH AS FIXED EFFECTS
###########################
library(ggeffects)
pred_effects <- ggpredict(best_model_refit,terms = c( "Length", "Food.Type"))

plot(pred_effects)

# install.packages("ggeffects")  # if needed
library(ggeffects)
library(ggplot2)




library(ggeffects)
library(ggplot2)

# 1️⃣ Get model predictions (includes 95% CI columns)
pred_df <- as.data.frame(
  ggpredict(best_model_refit, terms = c("Length [minmax]", "Food.Type"))
)


# 3️⃣ Plot
glmm_plot<- ggplot(pred_df,
       aes(x = x, y = predicted,
           color = group, fill = group, linetype = group)) +
  # 95% confidence interval ribbon
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.25, color = NA) +
  # Predicted lines
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("Cricket" = "#0072B2",  # orange
                                "Mealworm" = "#E69F00")) +  # blue
  scale_fill_manual(values  = c("Cricket" = "#0072B2",
                                "Mealworm" = "#E69F00")) +
  # 🔁 Cricket = solid, Mealworm = dashed
  scale_linetype_manual(values = c("Cricket" = "solid",
                                   "Mealworm" = "solid")) +
  theme_minimal(base_size = 14) +
  labs(
    title = "Predicted tortuosity as a function of food length",
    x = "Food length (cm)",
    y = "Predicted tortuosity",
    color = "Food type",
    fill  = "Food type",
    linetype = "Food type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    legend.position = "right"
  ) 

glmm_plot
# Save as high-resolution PDF in working directory
# Save the 2x3 grid of individual trial plots
ggsave(
  filename = "GLMM Predict",
  plot = glmm_plot,
  width =8,    # wide format to fit 3 plots across
  height = 6,    # height for 2 rows of plots
  dpi = 300,
  device = "pdf"
)
##################
#################

library(glmmTMB)
library(ggeffects)
library(ggplot2)

# 1️⃣ Get model predictions (on response scale)
pred_df <- as.data.frame(
  ggpredict(model, terms = c("Length [minmax]", "Food.Type"))
)

# 2️⃣ Plot predicted means + 95% CI ribbons
ggplot(pred_df, aes(x = x, y = predicted,
                    color = group, fill = group, linetype = group)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.25, color = NA) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  scale_fill_manual(values  = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  scale_linetype_manual(values = c("Cricket" = "solid", "Mealworm" = "solid")) +
  theme_minimal(base_size = 14) +
  labs(
    title = "Predicted straightness as a function of food length",
    x = "Food length (cm)",
    y = "Predicted straightness (0–1)",
    color = "Food type",
    fill  = "Food type",
    linetype = "Food type"
  ) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))

#############
#TO PLOT STRAIGHTNESS OF PATH
################
library(ggplot2)

## 1) Build a prediction grid across observed Length for both food types
len_seq <- seq(min(tor_total_data$Length, na.rm = TRUE),
               max(tor_total_data$Length, na.rm = TRUE), length.out = 200)

newdat <- expand.grid(
  Length    = len_seq,
  Food.Type = levels(factor(tor_total_data$Food.Type)),
  Colony.No = NA            # population-level predictions (no REs)
)

## 2) Predict on the LINK scale with SEs, then make 95% CIs and back-transform
#   (For Beta(logit), link = logit and inverse-link = plogis)
pr <- predict(
  model,
  newdata = newdat,
  type = "link",      # predict on link scale so we can form CIs
  se.fit = TRUE,
  re.form = NA        # exclude random effects => population-level
)

newdat$fit_link <- as.numeric(pr$fit)
newdat$se_link  <- as.numeric(pr$se.fit)

z <- 1.96
newdat$lo_link <- newdat$fit_link - z * newdat$se_link
newdat$hi_link <- newdat$fit_link + z * newdat$se_link

# back-transform to response scale (0–1)
newdat$pred      <- plogis(newdat$fit_link)
newdat$conf.low  <- plogis(newdat$lo_link)
newdat$conf.high <- plogis(newdat$hi_link)

## 3) Plot: lines + shaded 95% CI ribbons (no ggeffects)
ggplot(newdat,
       aes(x = Length, y = pred,
           color = Food.Type, fill = Food.Type, linetype = Food.Type)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = Food.Type),
              alpha = 0.25, color = NA) +
  geom_line(linewidth = 1.2) +
  # (keep both solid as in your snippet; change here if you want dashed vs solid)
  scale_linetype_manual(values = c("Cricket" = "solid", "Mealworm" = "solid")) +
  scale_color_manual(values = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  scale_fill_manual(values  = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_minimal(base_size = 14) +
  labs(
    title  = "Predicted straightness as a function of food length (glmmTMB)",
    x = "Food length (cm)",
    y = "Predicted straightness (0–1)",
    color = "Food type",
    fill  = "Food type",
    linetype = "Food type"
  )


####################################
library(ggplot2)

## 1) Build a prediction grid
len_seq <- seq(min(tor_total_data$Length, na.rm = TRUE),
               max(tor_total_data$Length, na.rm = TRUE), length.out = 200)

newdat <- expand.grid(
  Length    = len_seq,
  Food.Type = levels(factor(tor_total_data$Food.Type)),
  Colony.No = NA
)

## 2) Predict and back-transform (Beta model, logit link)
pr <- predict(model, newdata = newdat, type = "link", se.fit = TRUE, re.form = NA)
newdat$fit_link <- as.numeric(pr$fit)
newdat$se_link  <- as.numeric(pr$se.fit)

z <- 1.96
newdat$lo_link <- newdat$fit_link - z * newdat$se_link
newdat$hi_link <- newdat$fit_link + z * newdat$se_link

newdat$pred      <- plogis(newdat$fit_link)
newdat$conf.low  <- plogis(newdat$lo_link)
newdat$conf.high <- plogis(newdat$hi_link)

## 3) Plot
ggplot(newdat,
       aes(x = Length, y = pred,
           color = Food.Type, fill = Food.Type, linetype = Food.Type)) +
  # 95% CI ribbons
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = Food.Type),
              alpha = 0.25, color = NA) +
  # Prediction lines
  geom_line(linewidth = 1.2) +
  # Add dashed black horizontal line for straight-line path (no legend mapping)
  geom_hline(yintercept = 1, color = "black", linetype = "dashed", linewidth = 1) +
  # Label for the line
  annotate("text",
           x = 2.6,  # near the right edge
           y = 1.03,                       # slightly above the line
           label = "Straight line path",
           hjust = 1, size = 5, fontface = "italic") +
  # Manual color, fill, and linetype scales
  scale_color_manual(values = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  scale_fill_manual(values  = c("Cricket" = "#0072B2", "Mealworm" = "#E69F00")) +
  scale_linetype_manual(values = c("Cricket" = "solid", "Mealworm" = "solid")) +
  coord_cartesian(ylim = c(0, 1.05)) +
  theme_minimal(base_size = 14) +
  labs(
    title  = "Predicted straightness as a function of food length (glmmTMB)",
    x = "Food length (cm)",
    y = "Predicted straightness (0–1)",
    color = "Food type",
    fill  = "Food type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    legend.position = "right",
    legend.box = "vertical",
    legend.spacing.y = unit(0.3, "cm")
  )
summary (beta_model)
