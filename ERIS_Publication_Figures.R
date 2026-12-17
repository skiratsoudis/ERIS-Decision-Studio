#!/usr/bin/env Rscript

# ERIS publication figures - interactive RStudio edition
# Standalone, reproducible script with all case-study data embedded below.
#
# Usage from RStudio:
#   1. Open this file and press "Source".
#   2. All four result figures (manuscript Figures 2–5) are displayed in the Plot history.
#   3. Resize the RStudio Plot pane as desired.
#   4. Re-display one selected plot with show_figure("Figure_3").
#
# IMPORTANT: This script does not write PNG, TIFF, PDF, or any other figure
# file to the computer. It creates named ggplot objects and displays them only
# in the active R graphics device / RStudio Plot pane. Internal heat-map labels
# are deliberately black.

# -----------------------------------------------------------------------------
# 1. USER-ADJUSTABLE DISPLAY CONTROLS
# -----------------------------------------------------------------------------

BASE_SIZE        <- 15       # Large, publication-readable overall text
LABEL_SIZE       <- 4.8      # Numeric labels inside bars and heat maps
FONT_FAMILY      <- "sans"
TITLE_WRAP       <- 54       # Earlier wrapping protects the plot margins
SUBTITLE_WRAP    <- 68       # Earlier wrapping protects the plot margins
CAPTION_WRAP     <- 84       # Earlier wrapping protects the plot margins
SHOW_ON_SOURCE   <- "all"      # Display all four result figures (manuscript Figures 2–5) when sourced

required_packages <- c("ggplot2", "scales", "patchwork")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1L), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "Missing R packages: ", paste(missing_packages, collapse = ", "),
      ". Install them once with: install.packages(c(",
      paste(sprintf('"%s"', missing_packages), collapse = ", "), "))"
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
  library(patchwork)
})

options(scipen = 999, digits = 15)

# -----------------------------------------------------------------------------
# 2. EMBEDDED ERIS CASE-STUDY DATA
#    Source: ERIS_results_CASE STUDY.xlsx, solver status OPTIMAL.
# -----------------------------------------------------------------------------

policy <- data.frame(
  ScheduleID = c("S1", "S2", "S3", "S4"),
  ScheduleName = c(
    "Direct twin-axis sealift",
    "Split night sea-air bridge",
    "Western decoy loop",
    "Distributed coastal lift"
  ),
  Probability = c(
    0.297787421428365,
    0.528900582542032,
    0.0412936712404267,
    0.132018324789177
  ),
  ScheduleCost = c(95.60, 110.28, 105.16, 105.00),
  stringsAsFactors = FALSE
)

schedule_display <- c(
  "S1\nDirect twin-axis\nsealift",
  "S2\nSplit night sea-air\nbridge",
  "S3\nWestern decoy\nloop",
  "S4\nDistributed coastal\nlift"
)
policy$ScheduleLabel <- factor(schedule_display, levels = rev(schedule_display))

response <- data.frame(
  ObservationID = c("O1", "O2", "O3", "O4"),
  ObservationName = c(
    "Northern signature",
    "Eastern signature",
    "Western/deception signature",
    "Null or ambiguous observation"
  ),
  ObservationProbability = c(
    0.364985601447303,
    0.268981948987324,
    0.129719300975088,
    0.236313148590284
  ),
  BestActionID = c("A2", "A2", "A1", "A2"),
  BestAction = c(
    "Eastern corridor interdiction",
    "Eastern corridor interdiction",
    "Northern corridor interdiction",
    "Eastern corridor interdiction"
  ),
  ConditionalLoss = c(
    2760.29529590925,
    2034.11145374810,
    2278.29865415203,
    1992.28952711613
  ),
  ObjectiveShare = c(
    0.434075564735792,
    0.235739274662277,
    0.127335446334190,
    0.202849714267739
  ),
  stringsAsFactors = FALSE
)

observation_display <- c(
  "O1\nNorthern\nsignature",
  "O2\nEastern\nsignature",
  "O3\nWestern/deception\nsignature",
  "O4\nNull or ambiguous\nobservation"
)
response$ObservationLabel <- factor(
  observation_display,
  levels = rev(observation_display)
)

posterior <- data.frame(
  ObservationID = rep(c("O1", "O2", "O3", "O4"), times = 4L),
  PatternID = rep(c("G1", "G2", "G3", "G4"), each = 4L),
  PosteriorProbability = c(
    0.530327287325562, 0.166063609035563, 0.229562924861546, 0.126013902825468,
    0.362274964029228, 0.688206790777751, 0.407726975528185, 0.671440314299688,
    0.0169706713401907, 0.0230277559865398, 0.159165486284716, 0.0349482637650611,
    0.0904270773050193, 0.122701844200146, 0.203544613325553, 0.167597519109783
  ),
  stringsAsFactors = FALSE
)

posterior$ObservationID <- factor(
  posterior$ObservationID,
  levels = c("O1", "O2", "O3", "O4")
)
posterior$PatternID <- factor(
  posterior$PatternID,
  levels = rev(c("G1", "G2", "G3", "G4"))
)

payoff <- data.frame(
  ScheduleID = rep(c("S1", "S2", "S3", "S4"), each = 3L),
  ActionID = rep(c("A1", "A2", "A3"), times = 4L),
  RiskAdjustedLoss = c(
    3411.783750, 3653.116875, 1314.682500,
    1478.232250, 1580.587250, 2212.354125,
    2893.856250, 1915.665875,  870.633000,
    2121.217500, 2408.906875, 1490.835000
  ),
  stringsAsFactors = FALSE
)

payoff$ScheduleID <- factor(payoff$ScheduleID, levels = rev(c("S1", "S2", "S3", "S4")))
payoff$ActionID <- factor(payoff$ActionID, levels = c("A1", "A2", "A3"))

service <- data.frame(
  Island = rep(c("Asteria", "Boreas"), each = 6L),
  Commodity = rep(rep(c("Fuel", "Ammunition"), each = 3L), times = 2L),
  Period = rep(1:3, times = 4L),
  ServiceLevel = c(
    1.000000000000000, 0.952945868203603, 0.797135595755240,
    1.000000000000000, 0.974926360613918, 0.902882302339427,
    1.000000000000000, 0.818935832120228, 0.645918883303164,
    1.000000000000000, 0.884866591302400, 0.667118837279888
  ),
  stringsAsFactors = FALSE
)

service$Series <- factor(
  paste(service$Island, service$Commodity, sep = " — "),
  levels = rev(c(
    "Asteria — Fuel",
    "Asteria — Ammunition",
    "Boreas — Fuel",
    "Boreas — Ammunition"
  ))
)
service$Period <- factor(service$Period, levels = 1:3)

frontier <- data.frame(
  EntropyFloor = c(
    0.000000000000000,
    0.112491127357189,
    0.224982254714379,
    0.337473382071568,
    0.449964509428757,
    0.562455636785946,
    0.674946764143136,
    0.787437891500325,
    0.899929018857514
  ),
  Objective = c(
    2318.78056462661,
    2318.78056505437,
    2318.78056869654,
    2318.78057134552,
    2318.78055956281,
    2318.78057096682,
    2318.97128802403,
    2325.41122925796,
    2368.15233730134
  ),
  AchievedEntropy = c(
    0.669961124604572,
    0.669961132875808,
    0.669961109209292,
    0.669961091772106,
    0.669961206178641,
    0.669961082857241,
    0.674947127935468,
    0.787438485090159,
    0.899928960215651
  ),
  ExpectedCost = c(
    105.000000081427,
    105.000000080512,
    105.000000043859,
    105.000000016385,
    105.000000159913,
    105.000000016855,
    105.000000042460,
    105.000000121109,
    104.904846998580
  )
)

selected_policy <- data.frame(
  EntropyFloor = 0.72,
  Objective = 2320.95082192155,
  AchievedEntropy = 0.720002067658223,
  ExpectedCost = 105.000000301794
)

scenario_loss <- data.frame(
  Scenario = rep(c("W1  Baseline", "W2  Severe weather", "W3  Threat surge"), each = 4L),
  Component = rep(c("Demand shortfall", "Reserve deficit", "Platform loss", "Cargo loss"), times = 3L),
  Loss = c(
    395.694129521462, 623.517263138012, 93.001749251029, 164.677265834413,
    567.352235408822, 939.260313154746, 55.868858977528,  89.215466968151,
    1032.636816750766, 1072.857774775417, 93.001749251029, 164.677265834413
  ),
  stringsAsFactors = FALSE
)

scenario_loss$Scenario <- factor(
  scenario_loss$Scenario,
  levels = c("W1  Baseline", "W2  Severe weather", "W3  Threat surge")
)
scenario_loss$Component <- factor(
  scenario_loss$Component,
  levels = c("Demand shortfall", "Reserve deficit", "Platform loss", "Cargo loss")
)

# -----------------------------------------------------------------------------
# 3. REPRODUCIBILITY CHECKS FOR THE EMBEDDED DATA
# -----------------------------------------------------------------------------

stopifnot(abs(sum(policy$Probability) - 1) < 1e-12)
stopifnot(abs(sum(policy$Probability * policy$ScheduleCost) - 105.000000301794) < 1e-9)
posterior_sums <- aggregate(PosteriorProbability ~ ObservationID, posterior, sum)
stopifnot(all(abs(posterior_sums$PosteriorProbability - 1) < 1e-12))
stopifnot(all(service$ServiceLevel >= 0 & service$ServiceLevel <= 1))
stopifnot(all(frontier$Objective > 0), selected_policy$AchievedEntropy >= 0.72)

# -----------------------------------------------------------------------------
# 4. COMMON VISUAL DESIGN
# -----------------------------------------------------------------------------

eris_blue       <- "#183B56"
eris_teal       <- "#2A7F9E"
eris_gold       <- "#D99A2B"
eris_red        <- "#B64C4C"
eris_green      <- "#4E8B57"
eris_light_grid <- "#DCE3E8"
eris_dark       <- "#17212B"

wrap_plot_text <- function(text, width) {
  if (length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(text)
  }
  paste(strwrap(text, width = width), collapse = "\n")
}

theme_eris <- function(base_size = BASE_SIZE) {
  theme_minimal(base_size = base_size, base_family = FONT_FAMILY) +
    theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        face = "bold", colour = eris_dark, size = rel(1.18),
        lineheight = 1.02, margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        colour = "#4E6475", size = rel(0.96), lineheight = 1.04,
        margin = margin(b = 11)
      ),
      plot.caption = element_text(
        colour = "#607586", hjust = 0, size = rel(0.78),
        lineheight = 1.05, margin = margin(t = 9)
      ),
      axis.title = element_text(face = "bold", colour = eris_dark),
      axis.title.x = element_text(margin = margin(t = 9)),
      axis.title.y = element_text(margin = margin(r = 9)),
      axis.text = element_text(colour = eris_dark),
      axis.text.x = element_text(margin = margin(t = 6), lineheight = 0.96),
      axis.text.y = element_text(margin = margin(r = 5), lineheight = 0.96),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = eris_light_grid, linewidth = 0.35),
      legend.title = element_text(face = "bold"),
      legend.text = element_text(size = rel(0.93)),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.box.just = "left",
      legend.margin = margin(t = 3),
      plot.margin = margin(t = 15, r = 22, b = 16, l = 20, unit = "pt")
    )
}

# -----------------------------------------------------------------------------
# 5. FIGURE 2: OPTIMAL POLICY AND OBSERVATION-CONTINGENT RESPONSE
# -----------------------------------------------------------------------------

p_policy <- ggplot(policy, aes(x = Probability, y = ScheduleLabel)) +
  geom_col(width = 0.68, fill = eris_teal) +
  geom_text(
    aes(label = percent(Probability, accuracy = 0.1)),
    hjust = -0.12,
    colour = "black",
    size = LABEL_SIZE,
    family = FONT_FAMILY,
    fontface = "bold"
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.60),
    expand = expansion(mult = c(0, 0.01))
  ) +
  labs(
    title = wrap_plot_text("Defender mixed policy", 30),
    subtitle = wrap_plot_text(
      "Schedule probabilities; expected cost = 105.00",
      36
    ),
    x = "Selection probability",
    y = NULL
  ) +
  theme_eris() +
  theme(
    legend.position = "none",
    axis.text.y = element_text(
      face = "bold",
      size = rel(0.91),
      lineheight = 0.88
    )
  )

p_response <- ggplot(
  response,
  aes(x = ConditionalLoss, y = ObservationLabel, fill = BestActionID)
) +
  geom_col(width = 0.68) +
  geom_text(
    aes(
      label = paste0(
        BestActionID, " | ", comma(ConditionalLoss, accuracy = 0.1),
        "\np(o) = ", percent(ObservationProbability, accuracy = 0.1)
      )
    ),
    hjust = 1.05,
    colour = "black",
    size = LABEL_SIZE - 0.55,
    lineheight = 0.90,
    family = FONT_FAMILY,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(A1 = "#E8B45D", A2 = "#7CB7CC"),
    labels = c(A1 = "Northern corridor", A2 = "Eastern corridor")
  ) +
  scale_x_continuous(
    labels = comma_format(accuracy = 1),
    limits = c(0, 3000),
    expand = expansion(mult = c(0, 0.01))
  ) +
  labs(
    title = wrap_plot_text(
      "Adversarial best response after observation",
      34
    ),
    subtitle = wrap_plot_text(
      "Internal label: action | conditional loss | observation probability",
      42
    ),
    x = "Conditional risk-adjusted loss",
    y = NULL,
    fill = "Best response"
  ) +
  theme_eris() +
  guides(
    fill = guide_legend(
      nrow = 1,
      byrow = TRUE,
      title.position = "top"
    )
  ) +
  theme(
    axis.text.y = element_text(
      face = "bold",
      size = rel(0.89),
      lineheight = 0.88
    ),
    legend.text = element_text(size = rel(0.96))
  )

figure_1 <- (p_policy | p_response) +
  plot_layout(widths = c(0.88, 1.20), guides = "collect") +
  plot_annotation(
    title = wrap_plot_text(
      "ERIS optimal mixed resupply policy and adaptive interdiction response",
      70
    ),
    caption = wrap_plot_text(
      paste0(
        "Note: probabilities and losses are reproduced from the archived ERIS output. ",
        "Solver status: OPTIMAL; 60/60 reference checks passed."
      ),
      100
    ),
    theme = theme(
      plot.title = element_text(
        family = FONT_FAMILY,
        face = "bold",
        size = BASE_SIZE * 1.20,
        colour = eris_dark,
        lineheight = 1.02,
        margin = margin(t = 5, b = 8)
      ),
      plot.caption = element_text(
        family = FONT_FAMILY,
        size = BASE_SIZE * 0.75,
        colour = "#607586",
        lineheight = 1.04,
        margin = margin(t = 8)
      ),
      plot.margin = margin(t = 12, r = 22, b = 14, l = 22, unit = "pt")
    )
  ) &
  theme(legend.position = "bottom")

# -----------------------------------------------------------------------------
# 6. FIGURE 3: RISK-ADJUSTED PAYOFF HEAT MAP
# -----------------------------------------------------------------------------

figure_2 <- ggplot(payoff, aes(x = ActionID, y = ScheduleID, fill = RiskAdjustedLoss)) +
  geom_tile(colour = "white", linewidth = 1.1) +
  geom_text(
    aes(label = comma(RiskAdjustedLoss, accuracy = 0.1)),
    colour = "black",
    size = LABEL_SIZE,
    family = FONT_FAMILY,
    fontface = "bold"
  ) +
  scale_fill_gradientn(
    colours = c("#F2F7FA", "#D6E8EF", "#F4DE9B", "#EAAE63"),
    labels = comma_format(accuracy = 1)
  ) +
  scale_x_discrete(
    labels = c(
      A1 = "A1\nNorthern corridor",
      A2 = "A2\nEastern corridor",
      A3 = "A3\nPort/air approach"
    ),
    expand = expansion(add = 0)
  ) +
  scale_y_discrete(
    labels = c(
      S1 = "S1\nDirect twin-axis\nsealift",
      S2 = "S2\nSplit night sea-air\nbridge",
      S3 = "S3\nWestern decoy\nloop",
      S4 = "S4\nDistributed coastal\nlift"
    ),
    expand = expansion(add = 0)
  ) +
  labs(
    title = wrap_plot_text(
      "Risk-adjusted schedule–interdiction payoff matrix",
      TITLE_WRAP
    ),
    subtitle = wrap_plot_text(
      "Mean operational loss plus 0.35 × CVaR at the 0.80 confidence level",
      SUBTITLE_WRAP
    ),
    x = "Adversarial action",
    y = "Defender schedule",
    fill = "Risk-adjusted loss",
    caption = wrap_plot_text(
      paste0(
        "Higher values are worse for the defender. ",
        "All internal labels are black for print readability."
      ),
      CAPTION_WRAP
    )
  ) +
  guides(
    fill = guide_colourbar(
      title.position = "top",
      title.hjust = 0,
      label.position = "right",
      barwidth = grid::unit(0.48, "cm"),
      barheight = grid::unit(5.2, "cm")
    )
  ) +
  theme_eris() +
  theme(
    panel.grid = element_blank(),
    aspect.ratio = NULL,
    axis.text.x = element_text(
      face = "bold",
      size = rel(0.98),
      lineheight = 0.90
    ),
    axis.text.y = element_text(
      face = "bold",
      size = rel(0.94),
      lineheight = 0.88
    ),
    legend.position = "right",
    legend.direction = "vertical",
    legend.text = element_text(size = rel(0.96)),
    legend.title = element_text(face = "bold", size = rel(1.00))
  )

# -----------------------------------------------------------------------------
# 7. FIGURE 4: POLICY-WEIGHTED SUSTAINMENT SERVICE HEAT MAP
# -----------------------------------------------------------------------------

figure_3 <- ggplot(service, aes(x = Period, y = Series, fill = ServiceLevel)) +
  geom_tile(colour = "white", linewidth = 1.1) +
  geom_text(
    aes(label = percent(ServiceLevel, accuracy = 0.1)),
    colour = "black",
    size = LABEL_SIZE,
    family = FONT_FAMILY,
    fontface = "bold"
  ) +
  scale_fill_gradientn(
    colours = c("#D6604D", "#F2A65A", "#F6E58D", "#8BC56A"),
    limits = c(0.60, 1.00),
    oob = squish,
    labels = percent_format(accuracy = 1)
  ) +
  scale_x_discrete(expand = expansion(add = 0)) +
  scale_y_discrete(expand = expansion(add = 0)) +
  labs(
    title = wrap_plot_text(
      "Policy-weighted sustainment service",
      TITLE_WRAP
    ),
    subtitle = wrap_plot_text(
      "Expected fraction of demand satisfied under adaptive interdiction",
      SUBTITLE_WRAP
    ),
    x = "Period",
    y = NULL,
    fill = "Service",
    caption = wrap_plot_text(
      paste0(
        "Overall demand-weighted service = 87.6%; terminal-period service = 74.8%. ",
        "All internal values are rendered in black."
      ),
      CAPTION_WRAP
    )
  ) +
  guides(
    fill = guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = grid::unit(6.4, "cm"),
      barheight = grid::unit(0.36, "cm")
    )
  ) +
  theme_eris() +
  theme(
    panel.grid = element_blank(),
    aspect.ratio = NULL,
    axis.text.y = element_text(size = rel(0.88)),
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

# -----------------------------------------------------------------------------
# 8. FIGURE 5: PRICE OF POST-OBSERVATION UNPREDICTABILITY
# -----------------------------------------------------------------------------

base_objective <- frontier$Objective[[1L]]
selected_premium <- (selected_policy$Objective - base_objective) / base_objective
selected_label <- transform(
  selected_policy,
  LabelX = 0.905,
  LabelY = 2342.0
)

figure_4 <- ggplot(frontier, aes(x = EntropyFloor, y = Objective)) +
  geom_line(linewidth = 1.15, colour = eris_blue) +
  geom_point(size = 3.0, shape = 21, stroke = 0.8, fill = "white", colour = eris_blue) +
  geom_vline(
    xintercept = selected_policy$EntropyFloor,
    linetype = "dashed",
    linewidth = 0.7,
    colour = eris_red
  ) +
  geom_point(
    data = selected_policy,
    aes(x = EntropyFloor, y = Objective),
    inherit.aes = FALSE,
    size = 4.7,
    shape = 21,
    stroke = 1.0,
    fill = eris_red,
    colour = "white"
  ) +
  annotate(
    "segment",
    x = selected_policy$EntropyFloor + 0.007,
    y = selected_policy$Objective + 0.8,
    xend = 0.79,
    yend = 2334.0,
    linewidth = 0.45,
    colour = "#5B6570"
  ) +
  geom_label(
    data = selected_label,
    aes(
      x = LabelX,
      y = LabelY,
      label = paste0(
        "Selected policy\nH = ", number(AchievedEntropy, accuracy = 0.001),
        "\nLoss = ", comma(Objective, accuracy = 0.01),
        "\nPremium = ", percent(selected_premium, accuracy = 0.001)
      )
    ),
    inherit.aes = FALSE,
    hjust = 1,
    vjust = 0.5,
    family = FONT_FAMILY,
    size = LABEL_SIZE - 0.65,
    lineheight = 0.98,
    colour = "black",
    fill = "white",
    label.size = 0.35
  ) +
  scale_x_continuous(
    breaks = seq(0, 0.9, by = 0.1),
    labels = number_format(accuracy = 0.1),
    limits = c(0, 0.92),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    labels = comma_format(accuracy = 1),
    limits = c(2312, 2390),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    title = wrap_plot_text(
      "Risk–unpredictability frontier",
      TITLE_WRAP
    ),
    subtitle = wrap_plot_text(
      paste0(
        "Marginal sustainment loss steepens as the conditional-entropy ",
        "requirement increases over the evaluated range"
      ),
      SUBTITLE_WRAP
    ),
    x = "Required normalized conditional\nlogistics entropy",
    y = "Risk-adjusted objective",
    caption = wrap_plot_text(
      paste0(
        "The entropy-unconstrained solution already achieves H = 0.670. ",
        "The selected H = 0.720 policy incurs a 0.094% objective premium."
      ),
      CAPTION_WRAP
    )
  ) +
  theme_eris() +
  theme(legend.position = "none")

# -----------------------------------------------------------------------------
# 9. INTERACTIVE DISPLAY MANAGER (NO FILE OUTPUT)
# -----------------------------------------------------------------------------

FIGURES <- list(
  Figure_2 = figure_1,
  Figure_3 = figure_2,
  Figure_4 = figure_3,
  Figure_5 = figure_4
)

list_figures <- function() {
  names(FIGURES)
}

show_figure <- function(which = 1L) {
  if (is.numeric(which)) {
    if (length(which) != 1L || is.na(which) || which %% 1 != 0 ||
        which < 1L || which > length(FIGURES)) {
      stop(
        "Numeric figure selection must be an integer from 1 to ",
        length(FIGURES),
        ".",
        call. = FALSE
      )
    }
    figure_name <- names(FIGURES)[as.integer(which)]
  } else {
    if (length(which) != 1L || is.na(which) || !which %in% names(FIGURES)) {
      stop(
        "Unknown figure. Available names: ",
        paste(names(FIGURES), collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    figure_name <- which
  }

  print(FIGURES[[figure_name]])
  invisible(FIGURES[[figure_name]])
}

show_figures <- function(selection = SHOW_ON_SOURCE) {
  if (is.numeric(selection)) {
    return(show_figure(selection))
  }

  if (length(selection) != 1L || is.na(selection)) {
    stop("selection must contain exactly one non-missing value.", call. = FALSE)
  }

  selection_key <- tolower(selection)
  if (selection_key == "all") {
    keys <- names(FIGURES)
  } else if (selection_key == "main") {
    keys <- names(FIGURES)
  } else if (selection_key == "none") {
    keys <- character(0L)
  } else if (selection %in% names(FIGURES)) {
    keys <- selection
  } else {
    stop(
      "Unknown selection. Use 'all', 'main', 'none', or one of: ",
      paste(names(FIGURES), collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  for (key in keys) {
    print(FIGURES[[key]])
  }
  invisible(FIGURES[keys])
}

if (interactive()) {
  show_figures(SHOW_ON_SOURCE)
  message(
    "All four ERIS publication figures were displayed in order. ",
    "Use the Plot-history arrows to review them. Resize the Plot pane and run ",
    "show_figure(\"Figure_3\") or show_figure(\"Figure_4\") to redraw one figure."
  )
} else {
  message(
    "ERIS figure objects built successfully; no files were written. ",
    "Source this script interactively in RStudio to display them."
  )
}
