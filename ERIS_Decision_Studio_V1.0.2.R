###############################################################################
# ERIS_DECISION_STUDIO_V1.0.2.R
#
# Entropy-Regularized Island Sustainment (ERIS) Decision Studio
# Professional Shiny implementation of the mathematical formulation presented
# in Section 3, equations (1)-(36).
#
###############################################################################

required_packages <- c(
  "shiny", "shinythemes", "readxl", "openxlsx", "ggplot2", "DT",
  "dplyr", "tidyr", "scales", "zip", "xml2"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Missing required R package(s): ", paste(missing_packages, collapse = ", "),
    ". Run install_eris_packages.R, then restart the application."
  )
}

suppressPackageStartupMessages({
  library(shiny)
  library(shinythemes)
  library(readxl)
  library(openxlsx)
  library(ggplot2)
  library(DT)
  library(dplyr)
  library(tidyr)
  library(scales)
})

CVXR_AVAILABLE <- requireNamespace("CVXR", quietly = TRUE)
EPS <- 1e-10
ERIS_APP_VERSION <- "1.0.2"

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# =============================================================================
# 1. Numeric and validation utilities
# =============================================================================

as_chr <- function(x) trimws(as.character(x))

as_num <- function(x, default = NA_real_) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- default
  out
}

safe_scalar <- function(x, default = 0) {
  if (is.null(x) || length(x) == 0) return(default)
  out <- suppressWarnings(as.numeric(x[1]))
  if (!is.finite(out)) default else out
}

safe_chr_scalar <- function(x, default = "") {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return(default)
  out <- trimws(as.character(x[1]))
  if (!nzchar(out)) default else out
}

clamp <- function(x, lo, hi) pmin(hi, pmax(lo, x))

renormalize <- function(x) {
  x <- pmax(0, as.numeric(x))
  if (!is.finite(sum(x)) || sum(x) <= EPS) return(rep(1 / length(x), length(x)))
  x / sum(x)
}

response_tie_tolerance <- function(best_joint_loss, solver_tolerance) {
  scale <- max(1, abs(safe_scalar(best_joint_loss, 0)))
  max(1e-3, 25 * max(1e-10, safe_scalar(solver_tolerance, 1e-7)) * scale)
}

require_columns <- function(df, sheet, columns) {
  missing <- setdiff(columns, names(df))
  if (length(missing) > 0) {
    stop("Sheet '", sheet, "' is missing column(s): ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}

assert_unique <- function(df, sheet, columns) {
  key <- do.call(paste, c(df[columns], sep = "\r"))
  if (anyDuplicated(key)) {
    stop("Sheet '", sheet, "' contains duplicate key(s) in: ", paste(columns, collapse = ", "))
  }
  invisible(TRUE)
}

check_ids <- function(child, child_col, parent, parent_col, child_sheet) {
  missing <- setdiff(unique(child[[child_col]]), unique(parent[[parent_col]]))
  missing <- missing[!is.na(missing) & nzchar(missing)]
  if (length(missing) > 0) {
    stop(
      "Sheet '", child_sheet, "' references unknown ", parent_col, ": ",
      paste(missing, collapse = ", ")
    )
  }
  invisible(TRUE)
}

settings_as_list <- function(settings) {
  vals <- as.list(settings$Value)
  names(vals) <- as_chr(settings$Parameter)
  vals
}

setting_num <- function(settings, key, default) safe_scalar(settings[[key]] %||% default, default)
setting_chr <- function(settings, key, default) safe_chr_scalar(settings[[key]] %||% default, default)

make_key <- function(...) do.call(paste, c(list(...), sep = "|"))

lookup_named <- function(values, keys, requested, label) {
  idx <- match(requested, keys)
  if (anyNA(idx)) {
    miss <- unique(requested[is.na(idx)])
    stop("Missing ", label, " record(s): ", paste(head(miss, 8), collapse = ", "))
  }
  values[idx]
}

weighted_cvar <- function(losses, probabilities, alpha) {
  probabilities <- pmax(0, as.numeric(probabilities))
  probabilities <- probabilities / sum(probabilities)
  losses <- as.numeric(losses)
  ord <- order(losses)
  l <- losses[ord]
  p <- probabilities[ord]
  eta <- l[which(cumsum(p) + EPS >= alpha)[1]]
  cvar <- eta + sum(p * pmax(losses[ord] - eta, 0)) / (1 - alpha)
  list(VaR = eta, CVaR = cvar)
}

# =============================================================================
# 2. ERIS workbook reader and schema validation
# =============================================================================

ERIS_REQUIRED_SHEETS <- c(
  "Settings", "Schedules", "Missions", "CargoPlan", "Commodities",
  "Islands", "IslandCommodity", "Resources", "DepotSupply",
  "ForecastDemand", "Scenarios", "Demand", "Actions", "Observations",
  "ObservationChannel", "WeatherFactors", "InterdictionEffects"
)

read_sheet_df <- function(path, sheet) {
  readxl::read_excel(path, sheet = sheet, .name_repair = "unique") %>% as.data.frame()
}

read_eris_workbook <- function(path, display_name = basename(path)) {
  sheets <- readxl::excel_sheets(path)
  missing <- setdiff(ERIS_REQUIRED_SHEETS, sheets)
  if (length(missing) > 0) {
    stop("Missing required ERIS sheet(s): ", paste(missing, collapse = ", "))
  }

  d <- setNames(lapply(ERIS_REQUIRED_SHEETS, function(s) read_sheet_df(path, s)), ERIS_REQUIRED_SHEETS)

  optional <- c(
    "ExpectedSummary", "ExpectedPolicy", "ExpectedResponse",
    "ExpectedPayoffs", "ExpectedScenarioLosses", "DataDictionary"
  )
  for (s in intersect(optional, sheets)) d[[s]] <- read_sheet_df(path, s)

  require_columns(d$Settings, "Settings", c("Parameter", "Value"))
  require_columns(d$Schedules, "Schedules", c("ScheduleID", "ScheduleName", "PatternID"))
  require_columns(d$Missions, "Missions", c(
    "MissionID", "ScheduleID", "Origin", "DeparturePeriod", "FixedCost",
    "WeightCapacity", "VolumeCapacity", "PlatformLossValue", "ResourceID", "ResourceUse"
  ))
  require_columns(d$CargoPlan, "CargoPlan", c(
    "MissionID", "IslandID", "CommodityID", "ArrivalPeriod", "Quantity", "VariableCost"
  ))
  require_columns(d$Commodities, "Commodities", c(
    "CommodityID", "CommodityName", "UnitWeight", "UnitVolume", "CargoLossValue"
  ))
  require_columns(d$Islands, "Islands", c("IslandID", "IslandName"))
  require_columns(d$IslandCommodity, "IslandCommodity", c(
    "IslandID", "CommodityID", "InitialInventory", "StorageCapacity",
    "TerminalReserve", "ReservePenalty"
  ))
  require_columns(d$Resources, "Resources", c("ResourceID", "ResourceName", "Capacity"))
  require_columns(d$DepotSupply, "DepotSupply", c(
    "Origin", "CommodityID", "Period", "InitialSupply", "Replenishment"
  ))
  require_columns(d$ForecastDemand, "ForecastDemand", c(
    "IslandID", "CommodityID", "Period", "ForecastDemand"
  ))
  require_columns(d$Scenarios, "Scenarios", c(
    "ScenarioID", "ScenarioName", "Probability"
  ))
  require_columns(d$Demand, "Demand", c(
    "ScenarioID", "IslandID", "CommodityID", "Period", "Demand",
    "ShortagePenalty", "DiversionPenalty"
  ))
  require_columns(d$Actions, "Actions", c("ActionID", "ActionName"))
  require_columns(d$Observations, "Observations", c("ObservationID", "ObservationName"))
  require_columns(d$ObservationChannel, "ObservationChannel", c(
    "PatternID", "ObservationID", "Probability"
  ))
  require_columns(d$WeatherFactors, "WeatherFactors", c(
    "ScenarioID", "MissionID", "IslandID", "WeatherFactor"
  ))
  require_columns(d$InterdictionEffects, "InterdictionEffects", c(
    "ScenarioID", "ActionID", "MissionID", "IslandID", "Interdicted"
  ))

  id_columns <- list(
    Schedules = c("ScheduleID", "ScheduleName", "PatternID"),
    Missions = c("MissionID", "ScheduleID", "Origin", "ResourceID"),
    CargoPlan = c("MissionID", "IslandID", "CommodityID"),
    Commodities = c("CommodityID", "CommodityName"),
    Islands = c("IslandID", "IslandName"),
    IslandCommodity = c("IslandID", "CommodityID"),
    Resources = c("ResourceID", "ResourceName"),
    DepotSupply = c("Origin", "CommodityID"),
    ForecastDemand = c("IslandID", "CommodityID"),
    Scenarios = c("ScenarioID", "ScenarioName"),
    Demand = c("ScenarioID", "IslandID", "CommodityID"),
    Actions = c("ActionID", "ActionName"),
    Observations = c("ObservationID", "ObservationName"),
    ObservationChannel = c("PatternID", "ObservationID"),
    WeatherFactors = c("ScenarioID", "MissionID", "IslandID"),
    InterdictionEffects = c("ScenarioID", "ActionID", "MissionID", "IslandID")
  )
  for (sheet in names(id_columns)) {
    for (col in intersect(id_columns[[sheet]], names(d[[sheet]]))) {
      d[[sheet]][[col]] <- as_chr(d[[sheet]][[col]])
    }
  }

  numeric_columns <- list(
    Missions = c("DeparturePeriod", "FixedCost", "WeightCapacity", "VolumeCapacity", "PlatformLossValue", "ResourceUse"),
    CargoPlan = c("ArrivalPeriod", "Quantity", "VariableCost"),
    Commodities = c("UnitWeight", "UnitVolume", "CargoLossValue"),
    IslandCommodity = c("InitialInventory", "StorageCapacity", "TerminalReserve", "ReservePenalty"),
    Resources = "Capacity",
    DepotSupply = c("Period", "InitialSupply", "Replenishment"),
    ForecastDemand = c("Period", "ForecastDemand"),
    Scenarios = "Probability",
    Demand = c("Period", "Demand", "ShortagePenalty", "DiversionPenalty"),
    ObservationChannel = "Probability",
    WeatherFactors = "WeatherFactor",
    InterdictionEffects = "Interdicted"
  )
  for (sheet in names(numeric_columns)) {
    for (col in numeric_columns[[sheet]]) d[[sheet]][[col]] <- as_num(d[[sheet]][[col]])
  }

  assert_unique(d$Schedules, "Schedules", "ScheduleID")
  assert_unique(d$Missions, "Missions", "MissionID")
  assert_unique(d$CargoPlan, "CargoPlan", c("MissionID", "IslandID", "CommodityID", "ArrivalPeriod"))
  assert_unique(d$Commodities, "Commodities", "CommodityID")
  assert_unique(d$Islands, "Islands", "IslandID")
  assert_unique(d$IslandCommodity, "IslandCommodity", c("IslandID", "CommodityID"))
  assert_unique(d$Resources, "Resources", "ResourceID")
  assert_unique(d$DepotSupply, "DepotSupply", c("Origin", "CommodityID", "Period"))
  assert_unique(d$ForecastDemand, "ForecastDemand", c("IslandID", "CommodityID", "Period"))
  assert_unique(d$Scenarios, "Scenarios", "ScenarioID")
  assert_unique(d$Actions, "Actions", "ActionID")
  assert_unique(d$Observations, "Observations", "ObservationID")
  assert_unique(d$ObservationChannel, "ObservationChannel", c("PatternID", "ObservationID"))
  assert_unique(d$Demand, "Demand", c("ScenarioID", "IslandID", "CommodityID", "Period"))
  assert_unique(d$WeatherFactors, "WeatherFactors", c("ScenarioID", "MissionID", "IslandID"))
  assert_unique(d$InterdictionEffects, "InterdictionEffects", c("ScenarioID", "ActionID", "MissionID", "IslandID"))

  check_ids(d$Missions, "ScheduleID", d$Schedules, "ScheduleID", "Missions")
  check_ids(d$CargoPlan, "MissionID", d$Missions, "MissionID", "CargoPlan")
  check_ids(d$CargoPlan, "IslandID", d$Islands, "IslandID", "CargoPlan")
  check_ids(d$CargoPlan, "CommodityID", d$Commodities, "CommodityID", "CargoPlan")
  check_ids(d$IslandCommodity, "IslandID", d$Islands, "IslandID", "IslandCommodity")
  check_ids(d$IslandCommodity, "CommodityID", d$Commodities, "CommodityID", "IslandCommodity")
  check_ids(d$Demand, "ScenarioID", d$Scenarios, "ScenarioID", "Demand")
  check_ids(d$Demand, "IslandID", d$Islands, "IslandID", "Demand")
  check_ids(d$Demand, "CommodityID", d$Commodities, "CommodityID", "Demand")
  check_ids(d$ObservationChannel, "ObservationID", d$Observations, "ObservationID", "ObservationChannel")
  unknown_patterns <- setdiff(unique(d$Schedules$PatternID), unique(d$ObservationChannel$PatternID))
  if (length(unknown_patterns) > 0) {
    stop("ObservationChannel has no rows for schedule PatternID(s): ", paste(unknown_patterns, collapse = ", "))
  }
  check_ids(d$WeatherFactors, "ScenarioID", d$Scenarios, "ScenarioID", "WeatherFactors")
  check_ids(d$WeatherFactors, "MissionID", d$Missions, "MissionID", "WeatherFactors")
  check_ids(d$InterdictionEffects, "ScenarioID", d$Scenarios, "ScenarioID", "InterdictionEffects")
  check_ids(d$InterdictionEffects, "ActionID", d$Actions, "ActionID", "InterdictionEffects")
  check_ids(d$InterdictionEffects, "MissionID", d$Missions, "MissionID", "InterdictionEffects")

  if (any(!is.finite(d$Scenarios$Probability)) || any(d$Scenarios$Probability < 0)) {
    stop("Scenario probabilities must be finite and non-negative.")
  }
  if (abs(sum(d$Scenarios$Probability) - 1) > 1e-7) {
    stop("Scenario probabilities must sum to one.")
  }
  if (any(d$ObservationChannel$Probability < 0)) stop("Observation probabilities cannot be negative.")
  channel_sums <- d$ObservationChannel %>% group_by(PatternID) %>% summarise(p = sum(Probability), .groups = "drop")
  if (any(abs(channel_sums$p - 1) > 1e-7)) {
    stop("ObservationChannel probabilities must sum to one for every PatternID.")
  }
  if (any(d$WeatherFactors$WeatherFactor < 0 | d$WeatherFactors$WeatherFactor > 1)) {
    stop("WeatherFactor must lie in [0,1].")
  }
  if (any(d$InterdictionEffects$Interdicted < 0 | d$InterdictionEffects$Interdicted > 1)) {
    stop("Interdicted must lie in [0,1].")
  }
  if (any(d$CargoPlan$Quantity < 0) || any(abs(d$CargoPlan$Quantity - round(d$CargoPlan$Quantity)) > 1e-7)) {
    stop("CargoPlan quantities must be non-negative standardized integer units.")
  }

  settings <- settings_as_list(d$Settings)
  list(
    name = tools::file_path_sans_ext(display_name),
    path = path,
    data = d,
    settings = settings,
    sheets = sheets
  )
}

# =============================================================================
# 3. Pure-schedule feasibility and cost audit: equations (1)-(9)
# =============================================================================

compute_schedule_audits <- function(obj, tolerance = 1e-7) {
  d <- obj$data

  mission_audit <- d$CargoPlan %>%
    left_join(d$Missions, by = "MissionID") %>%
    left_join(d$Commodities, by = "CommodityID") %>%
    group_by(ScheduleID, MissionID, WeightCapacity, VolumeCapacity) %>%
    summarise(
      PayloadWeight = sum(Quantity * UnitWeight),
      PayloadVolume = sum(Quantity * UnitVolume),
      .groups = "drop"
    ) %>%
    mutate(
      WeightSlack = WeightCapacity - PayloadWeight,
      VolumeSlack = VolumeCapacity - PayloadVolume,
      PayloadFeasible = WeightSlack >= -tolerance & VolumeSlack >= -tolerance
    )

  resource_audit <- d$Missions %>%
    group_by(ScheduleID, ResourceID) %>%
    summarise(ResourceUse = sum(ResourceUse), .groups = "drop") %>%
    left_join(d$Resources, by = "ResourceID") %>%
    mutate(ResourceSlack = Capacity - ResourceUse, ResourceFeasible = ResourceSlack >= -tolerance)

  max_period <- max(c(d$ForecastDemand$Period, d$CargoPlan$ArrivalPeriod, d$DepotSupply$Period), na.rm = TRUE)
  planned_rows <- list()
  depot_rows <- list()

  for (sid in d$Schedules$ScheduleID) {
    mission_ids <- d$Missions$MissionID[d$Missions$ScheduleID == sid]
    sched_cargo <- d$CargoPlan[d$CargoPlan$MissionID %in% mission_ids, , drop = FALSE]

    for (origin in unique(d$Missions$Origin[d$Missions$ScheduleID == sid])) {
      for (kid in d$Commodities$CommodityID) {
        cumulative_out <- 0
        cumulative_available <- 0
        for (t in seq_len(max_period)) {
          mids_t <- d$Missions$MissionID[
            d$Missions$ScheduleID == sid & d$Missions$Origin == origin & d$Missions$DeparturePeriod == t
          ]
          cumulative_out <- cumulative_out + sum(d$CargoPlan$Quantity[
            d$CargoPlan$MissionID %in% mids_t & d$CargoPlan$CommodityID == kid
          ])
          supply_rows <- d$DepotSupply[
            d$DepotSupply$Origin == origin & d$DepotSupply$CommodityID == kid & d$DepotSupply$Period == t,
            , drop = FALSE
          ]
          cumulative_available <- cumulative_available + sum(supply_rows$InitialSupply + supply_rows$Replenishment)
          depot_rows[[length(depot_rows) + 1]] <- data.frame(
            ScheduleID = sid, Origin = origin, CommodityID = kid, Period = t,
            CumulativeOutbound = cumulative_out, CumulativeAvailable = cumulative_available,
            SupplySlack = cumulative_available - cumulative_out,
            DepotFeasible = cumulative_available - cumulative_out >= -tolerance
          )
        }
      }
    }

    for (iid in d$Islands$IslandID) {
      for (kid in d$Commodities$CommodityID) {
        ic <- d$IslandCommodity[d$IslandCommodity$IslandID == iid & d$IslandCommodity$CommodityID == kid, , drop = FALSE]
        if (nrow(ic) != 1) stop("IslandCommodity must contain every IslandID-CommodityID pair exactly once.")
        inv <- ic$InitialInventory[1]
        for (t in seq_len(max_period)) {
          delivery <- sum(sched_cargo$Quantity[
            sched_cargo$IslandID == iid & sched_cargo$CommodityID == kid & sched_cargo$ArrivalPeriod == t
          ])
          frow <- d$ForecastDemand[
            d$ForecastDemand$IslandID == iid & d$ForecastDemand$CommodityID == kid & d$ForecastDemand$Period == t,
            , drop = FALSE
          ]
          if (nrow(frow) != 1) stop("ForecastDemand must contain every island-commodity-period combination.")
          ending <- inv + delivery - frow$ForecastDemand[1]
          planned_rows[[length(planned_rows) + 1]] <- data.frame(
            ScheduleID = sid, IslandID = iid, CommodityID = kid, Period = t,
            BeginningInventory = inv, PlannedDelivery = delivery,
            ForecastDemand = frow$ForecastDemand[1], EndingInventory = ending,
            StorageCapacity = ic$StorageCapacity[1],
            InventoryFeasible = ending >= -tolerance & ending <= ic$StorageCapacity[1] + tolerance
          )
          inv <- ending
        }
      }
    }
  }

  depot_audit <- bind_rows(depot_rows)
  planned_inventory <- bind_rows(planned_rows)

  fixed_cost <- d$Missions %>%
    group_by(ScheduleID) %>% summarise(FixedCost = sum(FixedCost), .groups = "drop")
  variable_cost <- d$CargoPlan %>%
    left_join(d$Missions[, c("MissionID", "ScheduleID")], by = "MissionID") %>%
    group_by(ScheduleID) %>% summarise(VariableCost = sum(Quantity * VariableCost), .groups = "drop")
  schedule_costs <- d$Schedules %>%
    left_join(fixed_cost, by = "ScheduleID") %>%
    left_join(variable_cost, by = "ScheduleID") %>%
    mutate(
      FixedCost = ifelse(is.na(FixedCost), 0, FixedCost),
      VariableCost = ifelse(is.na(VariableCost), 0, VariableCost),
      ScheduleCost = FixedCost + VariableCost
    )

  payload_flags <- mission_audit %>% group_by(ScheduleID) %>%
    summarise(PayloadFeasible = all(PayloadFeasible), .groups = "drop")
  resource_flags <- resource_audit %>% group_by(ScheduleID) %>%
    summarise(ResourceFeasible = all(ResourceFeasible), .groups = "drop")
  depot_flags <- depot_audit %>% group_by(ScheduleID) %>%
    summarise(DepotFeasible = all(DepotFeasible), .groups = "drop")
  inventory_flags <- planned_inventory %>% group_by(ScheduleID) %>%
    summarise(PlannedInventoryFeasible = all(InventoryFeasible), .groups = "drop")

  schedule_audit <- d$Schedules %>%
    left_join(schedule_costs[, c("ScheduleID", "ScheduleCost")], by = "ScheduleID") %>%
    left_join(payload_flags, by = "ScheduleID") %>%
    left_join(resource_flags, by = "ScheduleID") %>%
    left_join(depot_flags, by = "ScheduleID") %>%
    left_join(inventory_flags, by = "ScheduleID") %>%
    mutate(
      across(c(PayloadFeasible, ResourceFeasible, DepotFeasible, PlannedInventoryFeasible), ~ifelse(is.na(.x), FALSE, .x)),
      OverallFeasible = PayloadFeasible & ResourceFeasible & DepotFeasible & PlannedInventoryFeasible
    )

  list(
    schedule_costs = schedule_costs,
    schedule_audit = schedule_audit,
    mission_audit = mission_audit,
    resource_audit = resource_audit,
    depot_audit = depot_audit,
    planned_inventory = planned_inventory
  )
}

# =============================================================================
# 4. Operational scenario evaluator: equations (10)-(22)
# =============================================================================

evaluate_operational_losses <- function(obj, alpha, lambda) {
  d <- obj$data
  scenario_losses <- list()
  inventory_detail <- list()

  wf_keys <- make_key(d$WeatherFactors$ScenarioID, d$WeatherFactors$MissionID, d$WeatherFactors$IslandID)
  int_keys <- make_key(
    d$InterdictionEffects$ScenarioID, d$InterdictionEffects$ActionID,
    d$InterdictionEffects$MissionID, d$InterdictionEffects$IslandID
  )
  commodity_loss <- setNames(d$Commodities$CargoLossValue, d$Commodities$CommodityID)
  max_period <- max(d$Demand$Period)

  for (sid in d$Schedules$ScheduleID) {
    mission_ids <- d$Missions$MissionID[d$Missions$ScheduleID == sid]
    sched_cargo <- d$CargoPlan[d$CargoPlan$MissionID %in% mission_ids, , drop = FALSE]

    for (aid in d$Actions$ActionID) {
      for (wid in d$Scenarios$ScenarioID) {
        demand_loss <- 0
        reserve_loss <- 0
        cargo_loss <- 0
        platform_loss <- 0

        for (mid in mission_ids) {
          cargo_m <- sched_cargo[sched_cargo$MissionID == mid, , drop = FALSE]
          hit_key <- make_key(wid, aid, mid, cargo_m$IslandID)
          hits <- lookup_named(d$InterdictionEffects$Interdicted, int_keys, hit_key, "InterdictionEffects")
          platform_value <- d$Missions$PlatformLossValue[d$Missions$MissionID == mid][1]
          platform_loss <- platform_loss + platform_value * max(hits, 0)
        }

        for (iid in d$Islands$IslandID) {
          for (kid in d$Commodities$CommodityID) {
            ic <- d$IslandCommodity[
              d$IslandCommodity$IslandID == iid & d$IslandCommodity$CommodityID == kid,
              , drop = FALSE
            ]
            inv <- ic$InitialInventory[1]

            for (t in seq_len(max_period)) {
              cargo_t <- sched_cargo[
                sched_cargo$IslandID == iid & sched_cargo$CommodityID == kid &
                  sched_cargo$ArrivalPeriod == t,
                , drop = FALSE
              ]
              planned_delivery <- sum(cargo_t$Quantity)
              realized_delivery <- 0

              if (nrow(cargo_t) > 0) {
                wf_key <- make_key(wid, cargo_t$MissionID, iid)
                hit_key <- make_key(wid, aid, cargo_t$MissionID, iid)
                weather <- lookup_named(d$WeatherFactors$WeatherFactor, wf_keys, wf_key, "WeatherFactors")
                hit <- lookup_named(d$InterdictionEffects$Interdicted, int_keys, hit_key, "InterdictionEffects")
                realized_delivery <- sum(cargo_t$Quantity * weather * (1 - hit))
                cargo_loss <- cargo_loss + sum(commodity_loss[kid] * cargo_t$Quantity * hit)
              }

              drow <- d$Demand[
                d$Demand$ScenarioID == wid & d$Demand$IslandID == iid &
                  d$Demand$CommodityID == kid & d$Demand$Period == t,
                , drop = FALSE
              ]
              if (nrow(drow) != 1) stop("Demand must contain every scenario-island-commodity-period combination.")

              available <- inv + realized_delivery
              unmet <- max(drow$Demand[1] - available, 0)
              surplus <- max(available - drow$Demand[1], 0)
              ending <- min(surplus, ic$StorageCapacity[1])
              diversion <- max(surplus - ic$StorageCapacity[1], 0)
              demand_loss <- demand_loss + drow$ShortagePenalty[1] * unmet + drow$DiversionPenalty[1] * diversion

              inventory_detail[[length(inventory_detail) + 1]] <- data.frame(
                ScheduleID = sid, ActionID = aid, ScenarioID = wid,
                IslandID = iid, CommodityID = kid, Period = t,
                PlannedDelivery = planned_delivery, RealizedDelivery = realized_delivery,
                BeginningInventory = inv, Demand = drow$Demand[1],
                UnmetDemand = unmet, SurplusDiversion = diversion,
                EndingInventory = ending
              )
              inv <- ending
            }
            reserve_deficit <- max(ic$TerminalReserve[1] - inv, 0)
            reserve_loss <- reserve_loss + reserve_deficit * ic$ReservePenalty[1]
          }
        }

        probability <- d$Scenarios$Probability[d$Scenarios$ScenarioID == wid][1]
        scenario_losses[[length(scenario_losses) + 1]] <- data.frame(
          ScheduleID = sid, ActionID = aid, ScenarioID = wid,
          ScenarioProbability = probability,
          DemandLoss = demand_loss, ReserveLoss = reserve_loss,
          PlatformLoss = platform_loss, CargoLoss = cargo_loss,
          TotalLoss = demand_loss + reserve_loss + platform_loss + cargo_loss
        )
      }
    }
  }

  scenario_losses <- bind_rows(scenario_losses)
  inventory_detail <- bind_rows(inventory_detail)

  payoff_rows <- list()
  for (sid in d$Schedules$ScheduleID) {
    for (aid in d$Actions$ActionID) {
      rows <- scenario_losses[
        scenario_losses$ScheduleID == sid & scenario_losses$ActionID == aid,
        , drop = FALSE
      ]
      mean_loss <- weighted.mean(rows$TotalLoss, rows$ScenarioProbability)
      tail <- weighted_cvar(rows$TotalLoss, rows$ScenarioProbability, alpha)
      payoff_rows[[length(payoff_rows) + 1]] <- data.frame(
        ScheduleID = sid, ActionID = aid, MeanLoss = mean_loss,
        VaR = tail$VaR, CVaR = tail$CVaR,
        RiskAdjustedLoss = mean_loss + lambda * tail$CVaR
      )
    }
  }

  list(
    scenario_losses = scenario_losses,
    inventory_detail = inventory_detail,
    payoffs = bind_rows(payoff_rows)
  )
}

# =============================================================================
# 5. Observation channel, conditional entropy and ERIS master: (23)-(36)
# =============================================================================

build_master_matrices <- function(obj, audits, operational) {
  d <- obj$data
  schedule_ids <- d$Schedules$ScheduleID
  action_ids <- d$Actions$ActionID
  observation_ids <- d$Observations$ObservationID
  pattern_ids <- unique(d$Schedules$PatternID)

  A <- matrix(0, nrow = length(pattern_ids), ncol = length(schedule_ids),
              dimnames = list(pattern_ids, schedule_ids))
  for (i in seq_along(schedule_ids)) {
    A[d$Schedules$PatternID[d$Schedules$ScheduleID == schedule_ids[i]], i] <- 1
  }

  Q <- matrix(0, nrow = length(observation_ids), ncol = length(pattern_ids),
              dimnames = list(observation_ids, pattern_ids))
  for (i in seq_len(nrow(d$ObservationChannel))) {
    row <- d$ObservationChannel[i, ]
    if (!(row$PatternID %in% pattern_ids)) next
    Q[row$ObservationID, row$PatternID] <- row$Probability
  }

  if (any(abs(colSums(Q) - 1) > 1e-7)) {
    stop("Every schedule PatternID must have a complete observation distribution summing to one.")
  }

  L <- matrix(NA_real_, nrow = length(schedule_ids), ncol = length(action_ids),
              dimnames = list(schedule_ids, action_ids))
  for (i in seq_len(nrow(operational$payoffs))) {
    row <- operational$payoffs[i, ]
    L[row$ScheduleID, row$ActionID] <- row$RiskAdjustedLoss
  }
  if (anyNA(L)) stop("The payoff matrix is incomplete.")

  costs <- setNames(
    audits$schedule_costs$ScheduleCost,
    audits$schedule_costs$ScheduleID
  )[schedule_ids]

  list(
    schedule_ids = schedule_ids,
    action_ids = action_ids,
    observation_ids = observation_ids,
    pattern_ids = pattern_ids,
    A = A, Q = Q, L = L, costs = as.numeric(costs)
  )
}

conditional_entropy <- function(x, matrices) {
  x <- renormalize(x)
  z <- as.numeric(matrices$A %*% x)
  joint <- sweep(matrices$Q, 2, z, `*`)
  p_o <- rowSums(joint)
  h <- 0
  for (o in seq_len(nrow(joint))) {
    if (p_o[o] <= EPS) next
    nz <- joint[o, ] > EPS
    h <- h - sum(joint[o, nz] * log(joint[o, nz] / p_o[o]))
  }
  if (length(matrices$pattern_ids) <= 1) return(0)
  h / log(length(matrices$pattern_ids))
}

master_metrics <- function(x, matrices) {
  x <- renormalize(x)
  Qs <- matrices$Q %*% matrices$A
  joint_action <- matrix(0, nrow = nrow(Qs), ncol = ncol(matrices$L),
                         dimnames = list(matrices$observation_ids, matrices$action_ids))
  for (o in seq_len(nrow(Qs))) {
    for (a in seq_len(ncol(matrices$L))) {
      joint_action[o, a] <- sum(x * Qs[o, ] * matrices$L[, a])
    }
  }
  best_idx <- max.col(joint_action, ties.method = "first")
  v <- joint_action[cbind(seq_len(nrow(joint_action)), best_idx)]
  z <- as.numeric(matrices$A %*% x)
  p_o <- as.numeric(matrices$Q %*% z)
  posterior <- matrix(0, nrow = length(p_o), ncol = length(z),
                      dimnames = list(matrices$observation_ids, matrices$pattern_ids))
  for (o in seq_along(p_o)) {
    if (p_o[o] > EPS) posterior[o, ] <- matrices$Q[o, ] * z / p_o[o]
  }
  list(
    x = x,
    objective = sum(v),
    expected_cost = sum(x * matrices$costs),
    entropy = conditional_entropy(x, matrices),
    pattern_probability = z,
    observation_probability = p_o,
    posterior = posterior,
    joint_action = joint_action,
    best_action_index = best_idx,
    best_action = matrices$action_ids[best_idx],
    v = v
  )
}

simplex_grid <- function(n, step = 0.02) {
  units <- max(1L, as.integer(round(1 / step)))
  rows <- list()
  recurse <- function(prefix, remaining, slots) {
    if (slots == 1L) {
      rows[[length(rows) + 1L]] <<- c(prefix, remaining)
      return(invisible(NULL))
    }
    for (u in 0:remaining) recurse(c(prefix, u), remaining - u, slots - 1L)
    invisible(NULL)
  }
  recurse(numeric(0), units, n)
  do.call(rbind, rows) / units
}

solve_master_grid <- function(matrices, cost_budget, entropy_floor, step = 0.02) {
  n <- length(matrices$schedule_ids)
  if (n > 7) stop("The approximate grid fallback supports at most seven schedules. Install CVXR for full-scale ERIS optimization.")
  if (step < 0.02) step <- 0.02
  if (n >= 6 && step < 0.05) step <- 0.05
  candidates <- simplex_grid(n, step)
  costs <- as.numeric(candidates %*% matrices$costs)
  feasible_cost <- costs <= cost_budget + 1e-9
  candidates <- candidates[feasible_cost, , drop = FALSE]
  if (nrow(candidates) == 0) stop("No grid policy satisfies the expected-cost ceiling.")
  ent <- apply(candidates, 1, conditional_entropy, matrices = matrices)
  candidates <- candidates[ent >= entropy_floor - 1e-9, , drop = FALSE]
  if (nrow(candidates) == 0) stop("No grid policy satisfies the conditional-entropy floor.")
  objectives <- apply(candidates, 1, function(x) master_metrics(x, matrices)$objective)
  best <- which.min(objectives)
  metrics <- master_metrics(candidates[best, ], matrices)
  metrics$status <- "APPROXIMATE_GRID"
  metrics$solver <- paste0("Deterministic simplex grid (step ", step, ")")
  metrics
}

choose_cvxr_solver <- function(preferred = "AUTO") {
  if (!CVXR_AVAILABLE) return(NA_character_)
  available <- CVXR::installed_solvers()
  preferred <- toupper(preferred %||% "AUTO")
  exp_cone_candidates <- c("CLARABEL", "ECOS", "SCS")
  if (preferred != "AUTO" && preferred %in% available && preferred %in% exp_cone_candidates) return(preferred)
  hit <- exp_cone_candidates[exp_cone_candidates %in% available]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

solve_master_cvxr <- function(matrices, cost_budget, entropy_floor, preferred_solver = "AUTO") {
  if (!CVXR_AVAILABLE) stop("CVXR is not installed.")
  solver <- choose_cvxr_solver(preferred_solver)
  if (is.na(solver)) stop("No CVXR exponential-cone solver is installed. Install ECOSolveR or SCS.")

  n_s <- length(matrices$schedule_ids)
  n_o <- length(matrices$observation_ids)
  n_g <- length(matrices$pattern_ids)
  n_a <- length(matrices$action_ids)

  if (n_g <= 1) stop("Conditional entropy requires at least two distinct targetable pattern classes.")

  x <- CVXR::Variable(n_s, nonneg = TRUE)
  v <- CVXR::Variable(n_o, nonneg = TRUE)
  z <- matrices$A %*% x
  constraints <- list(CVXR::sum_entries(x) == 1, t(matrices$costs) %*% x <= cost_budget)

  Qs <- matrices$Q %*% matrices$A
  for (o in seq_len(n_o)) {
    for (a in seq_len(n_a)) {
      coefficients <- Qs[o, ] * matrices$L[, a]
      constraints[[length(constraints) + 1]] <- v[o] >= t(coefficients) %*% x
    }
  }

  entropy_terms <- list()
  for (o in seq_len(n_o)) {
    p_o <- matrices$Q[o, , drop = FALSE] %*% z
    for (g in seq_len(n_g)) {
      joint_og <- matrices$Q[o, g] * z[g]
      entropy_terms[[length(entropy_terms) + 1]] <- -CVXR::rel_entr(joint_og, p_o)
    }
  }
  h_expr <- Reduce(`+`, entropy_terms) / log(n_g)
  constraints[[length(constraints) + 1]] <- h_expr >= entropy_floor

  problem <- CVXR::Problem(CVXR::Minimize(CVXR::sum_entries(v)), constraints)
  cvxr_exports <- getNamespaceExports("CVXR")
  if ("psolve" %in% cvxr_exports) {
    solver_value <- CVXR::psolve(problem, solver = solver)
    status_raw <- CVXR::status(problem)
    x_value <- as.numeric(CVXR::value(x))
  } else {
    solved <- CVXR::solve(problem, solver = solver, verbose = FALSE)
    solver_value <- as.numeric(solved$value)
    status_raw <- solved$status
    x_value <- as.numeric(solved$getValue(x))
  }
  status <- tolower(status_raw %||% "unknown")
  if (!(status %in% c("optimal", "optimal_inaccurate"))) {
    stop("CVXR returned status '", status_raw, "'.")
  }
  x_value[x_value < 1e-8] <- 0
  x_value <- renormalize(x_value)
  metrics <- master_metrics(x_value, matrices)
  metrics$status <- toupper(status)
  metrics$solver <- solver
  metrics$solver_objective <- as.numeric(solver_value)
  metrics
}

solve_eris_master <- function(
    matrices, cost_budget, entropy_floor, preferred_solver = "AUTO",
    allow_grid_fallback = TRUE, grid_step = 0.01) {
  cvxr_error <- NULL
  if (CVXR_AVAILABLE) {
    ans <- tryCatch(
      solve_master_cvxr(matrices, cost_budget, entropy_floor, preferred_solver),
      error = function(e) {
        cvxr_error <<- conditionMessage(e)
        NULL
      }
    )
    if (!is.null(ans)) return(ans)
  } else {
    cvxr_error <- "CVXR is not installed."
  }
  if (!isTRUE(allow_grid_fallback)) stop(cvxr_error)
  ans <- solve_master_grid(matrices, cost_budget, entropy_floor, grid_step)
  ans$warning <- paste("Exact exponential-cone solve unavailable:", cvxr_error)
  ans
}

estimate_max_entropy <- function(matrices, cost_budget, samples = 12000L, seed = 20260718L) {
  set.seed(seed)
  n <- length(matrices$schedule_ids)
  candidates <- rbind(rep(1 / n, n), diag(n))
  if (n <= 7) {
    random <- matrix(rexp(samples * n), nrow = samples, ncol = n)
    random <- random / rowSums(random)
    candidates <- rbind(candidates, random)
  }
  candidates <- candidates[as.numeric(candidates %*% matrices$costs) <= cost_budget + 1e-9, , drop = FALSE]
  if (nrow(candidates) == 0) return(0)
  max(apply(candidates, 1, conditional_entropy, matrices = matrices))
}

compute_frontier <- function(matrices, cost_budget, points, preferred_solver, grid_step) {
  h_max <- estimate_max_entropy(matrices, cost_budget)
  floors <- seq(0, h_max * 0.995, length.out = max(3, as.integer(points)))
  rows <- list()
  policies <- list()
  for (i in seq_along(floors)) {
    sol <- tryCatch(
      solve_eris_master(
        matrices, cost_budget, floors[i], preferred_solver,
        allow_grid_fallback = TRUE, grid_step = grid_step
      ),
      error = function(e) NULL
    )
    if (is.null(sol)) {
      rows[[i]] <- data.frame(
        EntropyFloor = floors[i], Objective = NA_real_, AchievedEntropy = NA_real_,
        ExpectedCost = NA_real_, Status = "INFEASIBLE_OR_FAILED"
      )
    } else {
      rows[[i]] <- data.frame(
        EntropyFloor = floors[i], Objective = sol$objective,
        AchievedEntropy = sol$entropy, ExpectedCost = sol$expected_cost,
        Status = sol$status
      )
      policies[[i]] <- data.frame(
        EntropyFloor = floors[i], ScheduleID = matrices$schedule_ids,
        Probability = sol$x
      )
    }
  }
  list(summary = bind_rows(rows), policies = bind_rows(policies), estimated_hmax = h_max)
}

# =============================================================================
# 6. Policy-conditioned operational outputs and verification
# =============================================================================

policy_operational_outputs <- function(obj, operational, matrices, solution) {
  d <- obj$data
  policy <- data.frame(
    ScheduleID = matrices$schedule_ids,
    Probability = solution$x,
    stringsAsFactors = FALSE
  ) %>%
    left_join(d$Schedules, by = "ScheduleID")

  response <- data.frame(
    ObservationID = matrices$observation_ids,
    ObservationProbability = solution$observation_probability,
    BestActionID = solution$best_action,
    JointWeightedLoss = solution$v,
    ConditionalExpectedLoss = ifelse(
      solution$observation_probability > EPS,
      solution$v / solution$observation_probability,
      0
    )
  ) %>%
    left_join(d$Observations, by = "ObservationID") %>%
    left_join(d$Actions, by = c("BestActionID" = "ActionID"))

  posterior <- as.data.frame(as.table(solution$posterior), stringsAsFactors = FALSE)
  names(posterior) <- c("ObservationID", "PatternID", "PosteriorProbability")

  Qs <- matrices$Q %*% matrices$A
  policy_inventory <- list()
  for (s in seq_along(matrices$schedule_ids)) {
    sid <- matrices$schedule_ids[s]
    for (o in seq_along(matrices$observation_ids)) {
      oid <- matrices$observation_ids[o]
      aid <- solution$best_action[o]
      obs_weight <- solution$x[s] * Qs[o, s]
      if (obs_weight <= EPS) next
      for (wid in d$Scenarios$ScenarioID) {
        scenario_weight <- d$Scenarios$Probability[d$Scenarios$ScenarioID == wid][1]
        rows <- operational$inventory_detail[
          operational$inventory_detail$ScheduleID == sid &
            operational$inventory_detail$ActionID == aid &
            operational$inventory_detail$ScenarioID == wid,
          , drop = FALSE
        ]
        rows$ObservationID <- oid
        rows$PolicyWeight <- obs_weight * scenario_weight
        policy_inventory[[length(policy_inventory) + 1]] <- rows
      }
    }
  }
  policy_inventory <- bind_rows(policy_inventory)

  service_summary <- policy_inventory %>%
    group_by(IslandID, CommodityID, Period) %>%
    summarise(
      ExpectedDemand = sum(PolicyWeight * Demand),
      ExpectedRealizedDelivery = sum(PolicyWeight * RealizedDelivery),
      ExpectedUnmetDemand = sum(PolicyWeight * UnmetDemand),
      ExpectedEndingInventory = sum(PolicyWeight * EndingInventory),
      ServiceLevel = ifelse(ExpectedDemand > EPS, 1 - ExpectedUnmetDemand / ExpectedDemand, 1),
      .groups = "drop"
    ) %>%
    left_join(d$Islands, by = "IslandID") %>%
    left_join(d$Commodities, by = "CommodityID")

  schedule_performance <- operational$payoffs %>%
    group_by(ScheduleID) %>%
    summarise(
      MeanRiskAdjustedLoss = mean(RiskAdjustedLoss),
      WorstActionLoss = max(RiskAdjustedLoss),
      BestActionLoss = min(RiskAdjustedLoss),
      .groups = "drop"
    ) %>%
    left_join(policy[, c("ScheduleID", "ScheduleName", "PatternID", "Probability")], by = "ScheduleID")

  list(
    policy = policy,
    response = response,
    posterior = posterior,
    policy_inventory = policy_inventory,
    service_summary = service_summary,
    schedule_performance = schedule_performance
  )
}

build_verification <- function(obj, solution, policy_outputs, operational) {
  d <- obj$data
  rows <- list()
  add_check <- function(category, item, expected, computed, tolerance, text_expected = NA_character_, text_computed = NA_character_) {
    expected_num <- suppressWarnings(as.numeric(expected)[1])
    computed_num <- suppressWarnings(as.numeric(computed)[1])
    numeric_check <- length(expected_num) == 1 && length(computed_num) == 1 &&
      !is.na(expected_num) && !is.na(computed_num) && is.finite(expected_num) && is.finite(computed_num)
    if (numeric_check) {
      difference <- abs(computed_num - expected_num)
      status <- ifelse(difference <= tolerance, "PASS", "CHECK")
    } else {
      difference <- NA_real_
      status <- ifelse(identical(as.character(text_expected), as.character(text_computed)), "PASS", "CHECK")
    }
    rows[[length(rows) + 1]] <<- data.frame(
      Category = category, Item = item, Expected = expected, Computed = computed,
      AbsoluteDifference = difference, Tolerance = tolerance, Status = status,
      ExpectedText = text_expected, ComputedText = text_computed,
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(d$ExpectedSummary)) {
    require_columns(d$ExpectedSummary, "ExpectedSummary", c("Metric", "ExpectedValue", "Tolerance"))
    computed <- c(
      Objective = solution$objective,
      ExpectedCost = solution$expected_cost,
      NormalizedConditionalEntropy = solution$entropy,
      ProbabilitySum = sum(solution$x)
    )
    for (i in seq_len(nrow(d$ExpectedSummary))) {
      metric <- as_chr(d$ExpectedSummary$Metric[i])
      if (metric %in% names(computed)) {
        add_check("Summary", metric, as_num(d$ExpectedSummary$ExpectedValue[i]), computed[[metric]], as_num(d$ExpectedSummary$Tolerance[i], 1e-4))
      }
    }
  }

  if (!is.null(d$ExpectedPolicy)) {
    require_columns(d$ExpectedPolicy, "ExpectedPolicy", c("ScheduleID", "ExpectedProbability"))
    for (i in seq_len(nrow(d$ExpectedPolicy))) {
      sid <- as_chr(d$ExpectedPolicy$ScheduleID[i])
      actual <- policy_outputs$policy$Probability[policy_outputs$policy$ScheduleID == sid][1]
      add_check("Policy", sid, as_num(d$ExpectedPolicy$ExpectedProbability[i]), actual, 1e-3)
    }
  }

  if (!is.null(d$ExpectedResponse)) {
    require_columns(d$ExpectedResponse, "ExpectedResponse", c("ObservationID", "BestActionID"))
    for (i in seq_len(nrow(d$ExpectedResponse))) {
      oid <- as_chr(d$ExpectedResponse$ObservationID[i])
      expected_action <- as_chr(d$ExpectedResponse$BestActionID[i])
      actual <- policy_outputs$response$BestActionID[policy_outputs$response$ObservationID == oid][1]
      has_loss_surface <-
        !is.null(solution$joint_action) &&
        oid %in% rownames(solution$joint_action) &&
        expected_action %in% colnames(solution$joint_action) &&
        as_chr(actual) %in% colnames(solution$joint_action)

      if (has_loss_surface) {
        row_losses <- solution$joint_action[oid, , drop = TRUE]
        best_loss <- max(row_losses)
        expected_action_loss <- row_losses[[expected_action]]
        actual_action_loss <- row_losses[[as_chr(actual)]]
        action_optimality_gap <- max(
          best_loss - expected_action_loss,
          best_loss - actual_action_loss,
          0
        )
        tie_tolerance <- response_tie_tolerance(
          best_loss,
          setting_num(obj$settings, "Tolerance", 1e-7)
        )
        add_check(
          "Adversarial response", oid,
          0, action_optimality_gap, tie_tolerance,
          expected_action, as_chr(actual)
        )
      } else {
        add_check(
          "Adversarial response", oid, NA_real_, NA_real_, 0,
          expected_action, as_chr(actual)
        )
      }
    }
  }

  if (!is.null(d$ExpectedPayoffs)) {
    require_columns(d$ExpectedPayoffs, "ExpectedPayoffs", c("ScheduleID", "ActionID", "RiskAdjustedLoss"))
    merged <- d$ExpectedPayoffs %>%
      mutate(ScheduleID = as_chr(ScheduleID), ActionID = as_chr(ActionID)) %>%
      inner_join(operational$payoffs, by = c("ScheduleID", "ActionID"), suffix = c(".Expected", ".Computed"))
    for (i in seq_len(nrow(merged))) {
      add_check(
        "Payoff", paste(merged$ScheduleID[i], merged$ActionID[i], sep = " / "),
        merged$RiskAdjustedLoss.Expected[i], merged$RiskAdjustedLoss.Computed[i], 1e-4
      )
    }
  }

  if (!is.null(d$ExpectedScenarioLosses)) {
    require_columns(d$ExpectedScenarioLosses, "ExpectedScenarioLosses", c("ScheduleID", "ActionID", "ScenarioID", "TotalLoss"))
    merged <- d$ExpectedScenarioLosses %>%
      mutate(
        ScheduleID = as_chr(ScheduleID),
        ActionID = as_chr(ActionID),
        ScenarioID = as_chr(ScenarioID)
      ) %>%
      inner_join(
        operational$scenario_losses,
        by = c("ScheduleID", "ActionID", "ScenarioID"),
        suffix = c(".Expected", ".Computed")
      )
    for (i in seq_len(nrow(merged))) {
      add_check(
        "Scenario loss",
        paste(merged$ScheduleID[i], merged$ActionID[i], merged$ScenarioID[i], sep = " / "),
        merged$TotalLoss.Expected[i], merged$TotalLoss.Computed[i], 1e-4
      )
    }
  }

  if (length(rows) == 0) {
    return(data.frame(
      Category = "Reference", Item = "No embedded expected results",
      Expected = NA_real_, Computed = NA_real_, AbsoluteDifference = NA_real_,
      Tolerance = NA_real_, Status = "NOT_AVAILABLE",
      ExpectedText = NA_character_, ComputedText = NA_character_
    ))
  }
  bind_rows(rows)
}

compute_eris <- function(obj, overrides = list(), include_frontier = TRUE) {
  s <- obj$settings
  alpha <- clamp(safe_scalar(overrides$alpha, setting_num(s, "Alpha", 0.90)), 0.01, 0.999)
  lambda <- max(0, safe_scalar(overrides$lambda, setting_num(s, "Lambda", 0.25)))
  cost_budget <- max(0, safe_scalar(overrides$cost_budget, setting_num(s, "CostBudget", 1e12)))
  entropy_floor <- clamp(safe_scalar(overrides$entropy_floor, setting_num(s, "EntropyFloor", 0)), 0, 1)
  preferred_solver <- safe_chr_scalar(overrides$solver, setting_chr(s, "Solver", "AUTO"))
  tolerance <- max(1e-10, setting_num(s, "Tolerance", 1e-7))
  frontier_points <- max(3, round(safe_scalar(overrides$frontier_points, setting_num(s, "FrontierPoints", 7))))
  grid_step <- clamp(safe_scalar(overrides$grid_step, setting_num(s, "FallbackGridStep", 0.01)), 0.005, 0.20)

  audits <- compute_schedule_audits(obj, tolerance)
  if (any(!audits$schedule_audit$OverallFeasible)) {
    failed <- audits$schedule_audit$ScheduleID[!audits$schedule_audit$OverallFeasible]
    stop("Pure schedule feasibility failed for: ", paste(failed, collapse = ", "), ". Inspect the audit sheets.")
  }
  operational <- evaluate_operational_losses(obj, alpha, lambda)
  matrices <- build_master_matrices(obj, audits, operational)
  solution <- solve_eris_master(
    matrices, cost_budget, entropy_floor, preferred_solver,
    allow_grid_fallback = TRUE, grid_step = grid_step
  )
  policy_outputs <- policy_operational_outputs(obj, operational, matrices, solution)
  frontier <- if (isTRUE(include_frontier)) {
    compute_frontier(matrices, cost_budget, frontier_points, preferred_solver, grid_step)
  } else {
    list(summary = data.frame(), policies = data.frame(), estimated_hmax = NA_real_)
  }
  verification <- build_verification(obj, solution, policy_outputs, operational)

  list(
    settings = list(
      Alpha = alpha, Lambda = lambda, CostBudget = cost_budget,
      EntropyFloor = entropy_floor, SolverRequested = preferred_solver,
      SolverUsed = solution$solver, SolverStatus = solution$status,
      Tolerance = tolerance, FrontierPoints = frontier_points,
      GridStep = grid_step
    ),
    audits = audits,
    operational = operational,
    matrices = matrices,
    solution = solution,
    policy_outputs = policy_outputs,
    frontier = frontier,
    verification = verification
  )
}

# =============================================================================
# 7. Professional Excel result export
# =============================================================================

excel_safe <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (nm in names(df)) {
    if (is.list(df[[nm]])) df[[nm]] <- vapply(df[[nm]], toString, character(1))
  }
  df
}

xml_self_closing_tags <- function(xml, tag_name) {
  matches <- gregexpr(
    paste0("<", tag_name, "\\b[^>]*/>"),
    xml,
    perl = TRUE
  )[[1]]
  if (length(matches) == 1L && matches[1] == -1L) return(character())
  regmatches(xml, list(matches))[[1]]
}

xml_opening_tags <- function(xml, tag_name) {
  matches <- gregexpr(
    paste0("<", tag_name, "\\b[^>]*>"),
    xml,
    perl = TRUE
  )[[1]]
  if (length(matches) == 1L && matches[1] == -1L) return(character())
  regmatches(xml, list(matches))[[1]]
}

xml_attribute <- function(tag, attribute) {
  match <- regexec(
    paste0("\\b", attribute, "=\"([^\"]*)\""),
    tag,
    perl = TRUE
  )
  parts <- regmatches(tag, match)[[1]]
  if (length(parts) < 2L) NA_character_ else parts[2]
}

relationship_target_path <- function(package_root, relationship_file, target) {
  if (startsWith(target, "/")) {
    candidate <- file.path(package_root, sub("^/", "", target))
  } else {
    candidate <- file.path(dirname(dirname(relationship_file)), target)
  }
  normalizePath(candidate, winslash = "/", mustWork = FALSE)
}

clean_openxlsx_package <- function(package_root) {
  relationship_files <- list.files(
    package_root,
    pattern = "\\.rels$",
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE
  )
  removed_relationships <- 0L

  for (relationship_file in relationship_files) {
    xml <- paste(readLines(relationship_file, warn = FALSE, encoding = "UTF-8"), collapse = "")
    tags <- xml_self_closing_tags(xml, "Relationship")
    for (tag in tags) {
      target <- xml_attribute(tag, "Target")
      target_mode <- xml_attribute(tag, "TargetMode")
      relationship_type <- xml_attribute(tag, "Type")
      if (is.na(target) || identical(target_mode, "External")) next

      target_path <- relationship_target_path(package_root, relationship_file, target)
      is_drawing_relationship <-
        !is.na(relationship_type) &&
        grepl("/(drawing|vmlDrawing)$", relationship_type, perl = TRUE)

      if (is_drawing_relationship && !file.exists(target_path)) {
        xml <- gsub(tag, "", xml, fixed = TRUE)
        removed_relationships <- removed_relationships + 1L
      }
    }
    writeLines(xml, relationship_file, useBytes = TRUE)
  }

  content_types_file <- file.path(package_root, "[Content_Types].xml")
  if (!file.exists(content_types_file)) stop("The generated XLSX package has no [Content_Types].xml part.")
  content_types <- paste(readLines(content_types_file, warn = FALSE, encoding = "UTF-8"), collapse = "")
  overrides <- xml_self_closing_tags(content_types, "Override")
  removed_overrides <- 0L

  for (tag in overrides) {
    part_name <- xml_attribute(tag, "PartName")
    if (is.na(part_name)) next
    part_path <- file.path(package_root, sub("^/", "", part_name))
    is_missing_drawing <-
      startsWith(sub("^/", "", part_name), "xl/drawings/") &&
      !file.exists(part_path)
    if (is_missing_drawing) {
      content_types <- gsub(tag, "", content_types, fixed = TRUE)
      removed_overrides <- removed_overrides + 1L
    }
  }
  writeLines(content_types, content_types_file, useBytes = TRUE)

  list(
    removed_relationships = removed_relationships,
    removed_content_type_overrides = removed_overrides
  )
}

excel_column_number <- function(column_letters) {
  values <- utf8ToInt(toupper(column_letters)) - utf8ToInt("A") + 1L
  Reduce(function(total, value) total * 26L + value, values, init = 0L)
}

apply_print_layout_to_package <- function(package_root) {
  worksheet_files <- list.files(
    file.path(package_root, "xl", "worksheets"),
    pattern = "^sheet[0-9]+\\.xml$",
    full.names = TRUE
  )
  if (length(worksheet_files) == 0) stop("The generated XLSX package contains no worksheets.")

  for (worksheet_file in worksheet_files) {
    xml <- paste(readLines(worksheet_file, warn = FALSE, encoding = "UTF-8"), collapse = "")
    worksheet_openings <- gregexpr("<worksheet\\b", xml, perl = TRUE)[[1]]
    worksheet_opening_count <- if (worksheet_openings[1] == -1L) 0L else length(worksheet_openings)
    if (worksheet_opening_count != 1L || !grepl("</worksheet>", xml, fixed = TRUE)) {
      stop("The worksheet XML is malformed before print-layout processing: ", basename(worksheet_file))
    }

    cell_tags <- xml_opening_tags(xml, "c")
    cell_columns <- vapply(cell_tags, function(tag) {
      reference <- xml_attribute(tag, "r")
      if (is.na(reference)) return(1L)
      letters <- sub("^([A-Z]+).*$", "\\1", reference, perl = TRUE)
      excel_column_number(letters)
    }, integer(1))
    max_column <- if (length(cell_columns) == 0) 1L else max(cell_columns)
    orientation <- if (max_column > 6L) "landscape" else "portrait"
    fit_height <- if (identical(basename(worksheet_file), "sheet1.xml")) 1L else 0L

    if (grepl("<pageSetUpPr\\b", xml, perl = TRUE)) {
      xml <- sub(
        "<pageSetUpPr\\b[^>]*/>",
        '<pageSetUpPr fitToPage="1"/>',
        xml,
        perl = TRUE
      )
    } else if (grepl("</sheetPr>", xml, fixed = TRUE)) {
      xml <- sub(
        "</sheetPr>",
        '<pageSetUpPr fitToPage="1"/></sheetPr>',
        xml,
        fixed = TRUE
      )
    } else {
      stop("The worksheet has no sheetPr element: ", basename(worksheet_file))
    }

    page_setup_tags <- xml_self_closing_tags(xml, "pageSetup")
    if (length(page_setup_tags) != 1L) {
      stop("The worksheet must contain exactly one pageSetup element: ", basename(worksheet_file))
    }
    relationship_id <- xml_attribute(page_setup_tags[1], "r:id")
    relationship_attribute <- if (is.na(relationship_id)) "" else paste0(' r:id="', relationship_id, '"')
    replacement <- paste0(
      '<pageSetup paperSize="9" orientation="', orientation,
      '" fitToWidth="1" fitToHeight="', fit_height,
      '" horizontalDpi="300" verticalDpi="300"',
      relationship_attribute, '/>'
    )
    xml <- gsub(page_setup_tags[1], replacement, xml, fixed = TRUE)
    writeLines(xml, worksheet_file, useBytes = TRUE)
  }
  invisible(TRUE)
}

validate_openxml_package <- function(package_root) {
  required_parts <- c("[Content_Types].xml", "_rels/.rels", "xl/workbook.xml")
  missing_required <- required_parts[!file.exists(file.path(package_root, required_parts))]
  if (length(missing_required) > 0) {
    stop("The generated XLSX package is missing: ", paste(missing_required, collapse = ", "))
  }

  xml_parts <- list.files(
    package_root,
    pattern = "\\.(xml|rels)$",
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE
  )
  for (xml_part in xml_parts) {
    tryCatch(
      xml2::read_xml(xml_part),
      error = function(error) {
        stop(
          "Malformed OOXML part '", basename(xml_part), "': ",
          conditionMessage(error),
          call. = FALSE
        )
      }
    )
  }

  relationship_files <- list.files(
    package_root,
    pattern = "\\.rels$",
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE
  )
  missing_targets <- character()
  for (relationship_file in relationship_files) {
    xml <- paste(readLines(relationship_file, warn = FALSE, encoding = "UTF-8"), collapse = "")
    for (tag in xml_self_closing_tags(xml, "Relationship")) {
      target <- xml_attribute(tag, "Target")
      target_mode <- xml_attribute(tag, "TargetMode")
      if (is.na(target) || identical(target_mode, "External")) next
      target_path <- relationship_target_path(package_root, relationship_file, target)
      if (!file.exists(target_path)) {
        missing_targets <- c(
          missing_targets,
          paste0(basename(relationship_file), " -> ", target)
        )
      }
    }
  }
  if (length(missing_targets) > 0) {
    stop(
      "The generated XLSX package contains missing relationship targets: ",
      paste(unique(missing_targets), collapse = "; ")
    )
  }

  content_types_file <- file.path(package_root, "[Content_Types].xml")
  content_types <- paste(readLines(content_types_file, warn = FALSE, encoding = "UTF-8"), collapse = "")
  missing_overrides <- character()
  for (tag in xml_self_closing_tags(content_types, "Override")) {
    part_name <- xml_attribute(tag, "PartName")
    if (is.na(part_name)) next
    if (!file.exists(file.path(package_root, sub("^/", "", part_name)))) {
      missing_overrides <- c(missing_overrides, part_name)
    }
  }
  if (length(missing_overrides) > 0) {
    stop(
      "The generated XLSX package contains content-type declarations for missing parts: ",
      paste(unique(missing_overrides), collapse = ", ")
    )
  }
  invisible(TRUE)
}

finalize_eris_xlsx <- function(openxlsx_file, destination) {
  package_root <- tempfile("eris_xlsx_package_")
  dir.create(package_root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(package_root, recursive = TRUE, force = TRUE), add = TRUE)

  utils::unzip(openxlsx_file, exdir = package_root)
  clean_openxlsx_package(package_root)
  apply_print_layout_to_package(package_root)
  validate_openxml_package(package_root)

  destination_dir <- dirname(destination)
  if (!dir.exists(destination_dir)) dir.create(destination_dir, recursive = TRUE)
  finalized <- tempfile("eris_finalized_", tmpdir = destination_dir, fileext = ".xlsx")
  on.exit(unlink(finalized, force = TRUE), add = TRUE)

  archive_roots <- list.files(package_root, all.files = TRUE, no.. = TRUE)
  zip::zipr(
    zipfile = finalized,
    files = archive_roots,
    recurse = TRUE,
    include_directories = FALSE,
    root = package_root
  )
  archive_parts <- utils::unzip(finalized, list = TRUE)$Name
  required_archive_parts <- c("[Content_Types].xml", "xl/workbook.xml")
  if (!all(required_archive_parts %in% archive_parts)) {
    stop("The finalized XLSX archive is incomplete.")
  }

  verification_root <- tempfile("eris_final_validation_")
  dir.create(verification_root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(verification_root, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(finalized, exdir = verification_root)
  validate_openxml_package(verification_root)

  if (!file.copy(finalized, destination, overwrite = TRUE, copy.mode = FALSE)) {
    stop("The finalized ERIS workbook could not be written to the requested destination.")
  }
  invisible(destination)
}

add_result_sheet <- function(wb, sheet_name, data, title, subtitle = NULL, status_column = NULL) {
  data <- excel_safe(data)
  addWorksheet(wb, sheet_name, gridLines = FALSE, tabColour = "#1F4E79")
  writeData(wb, sheet_name, title, startRow = 1, startCol = 1)
  addStyle(wb, sheet_name, createStyle(
    fontName = "Aptos Display", fontSize = 16, textDecoration = "bold",
    fontColour = "#FFFFFF", fgFill = "#17365D", halign = "left", valign = "center"
  ), rows = 1, cols = 1:max(1, ncol(data)), gridExpand = TRUE, stack = TRUE)
  setRowHeights(wb, sheet_name, 1, 28)
  if (!is.null(subtitle)) {
    writeData(wb, sheet_name, subtitle, startRow = 2, startCol = 1)
    addStyle(wb, sheet_name, createStyle(
      fontName = "Aptos", fontSize = 10, fontColour = "#52606D",
      textDecoration = "italic", wrapText = TRUE
    ), rows = 2, cols = 1:max(1, ncol(data)), gridExpand = TRUE, stack = TRUE)
    setRowHeights(wb, sheet_name, 2, 30)
  }
  if (nrow(data) > 0 && ncol(data) > 0) {
    writeDataTable(
      wb, sheet_name, data, startRow = 4, startCol = 1,
      tableStyle = "TableStyleMedium2", withFilter = TRUE
    )
    freezePane(wb, sheet_name, firstActiveRow = 5, firstActiveCol = 1)
    setColWidths(wb, sheet_name, cols = seq_len(ncol(data)), widths = "auto")
    wide <- which(vapply(data, function(x) is.character(x) && max(nchar(x), na.rm = TRUE) > 24, logical(1)))
    if (length(wide) > 0) setColWidths(wb, sheet_name, cols = wide, widths = 28)
    numeric_cols <- which(vapply(data, is.numeric, logical(1)))
    if (length(numeric_cols) > 0) {
      addStyle(wb, sheet_name, createStyle(numFmt = "0.0000"), rows = 5:(4 + nrow(data)), cols = numeric_cols, gridExpand = TRUE, stack = TRUE)
    }
    if (!is.null(status_column) && status_column %in% names(data)) {
      cidx <- match(status_column, names(data))
      conditionalFormatting(wb, sheet_name, cols = cidx, rows = 5:(4 + nrow(data)),
                            rule = '=="PASS"', style = createStyle(fontColour = "#006100", bgFill = "#C6EFCE"))
      conditionalFormatting(wb, sheet_name, cols = cidx, rows = 5:(4 + nrow(data)),
                            rule = '=="CHECK"', style = createStyle(fontColour = "#9C0006", bgFill = "#FFC7CE"))
    }
  }
  invisible(wb)
}

write_eris_results <- function(result, obj, file) {
  wb <- createWorkbook(creator = "ERIS Decision Studio")
  blue <- "#17365D"
  teal <- "#0E7490"
  green <- "#15803D"

  addWorksheet(wb, "Dashboard", gridLines = FALSE, tabColour = blue)
  mergeCells(wb, "Dashboard", cols = 1:12, rows = 1)
  writeData(wb, "Dashboard", "ERIS DECISION STUDIO — COMPUTATIONAL RESULTS", 1, 1)
  addStyle(wb, "Dashboard", createStyle(
    fontName = "Aptos Display", fontSize = 20, textDecoration = "bold",
    fontColour = "#FFFFFF", fgFill = blue, halign = "left", valign = "center"
  ), rows = 1, cols = 1:12, gridExpand = TRUE)
  setRowHeights(wb, "Dashboard", 1, 36)

  summary_cards <- data.frame(
    Metric = c("Objective", "Expected cost", "Conditional entropy", "Solver status"),
    Value = c(
      sprintf("%.4f", result$solution$objective),
      sprintf("%.4f / %.4f", result$solution$expected_cost, result$settings$CostBudget),
      sprintf("%.4f / %.4f", result$solution$entropy, result$settings$EntropyFloor),
      paste(result$settings$SolverUsed, result$settings$SolverStatus)
    )
  )
  writeData(wb, "Dashboard", summary_cards, startRow = 3, startCol = 1, colNames = FALSE)
  addStyle(wb, "Dashboard", createStyle(fontName = "Aptos", fontSize = 11, fontColour = "#52606D"), rows = 3:6, cols = 1)
  addStyle(wb, "Dashboard", createStyle(fontName = "Aptos Display", fontSize = 14, textDecoration = "bold", fontColour = blue), rows = 3:6, cols = 2)

  policy_export <- result$policy_outputs$policy %>%
    left_join(result$audits$schedule_costs[, c("ScheduleID", "ScheduleCost")], by = "ScheduleID") %>%
    select(ScheduleID, ScheduleName, PatternID, Probability, ScheduleCost)
  response_export <- result$policy_outputs$response %>%
    select(ObservationID, ObservationName, ObservationProbability, BestActionID, ActionName, ConditionalExpectedLoss)
  writeDataTable(wb, "Dashboard", policy_export, startRow = 9, startCol = 1, tableStyle = "TableStyleMedium2")
  writeDataTable(wb, "Dashboard", response_export, startRow = 9, startCol = 7, tableStyle = "TableStyleMedium4")
  writeData(wb, "Dashboard", "Optimized mixed resupply policy", 8, 1)
  writeData(wb, "Dashboard", "Observation-contingent adversarial response", 8, 7)
  addStyle(wb, "Dashboard", createStyle(textDecoration = "bold", fontColour = blue, fontSize = 12), rows = 8, cols = c(1, 7))
  setColWidths(wb, "Dashboard", cols = 1:12, widths = c(12, 28, 12, 14, 14, 3, 12, 25, 16, 13, 30, 18))
  addStyle(wb, "Dashboard", createStyle(numFmt = "0.00%"), rows = 10:(9 + nrow(policy_export)), cols = 4, gridExpand = TRUE, stack = TRUE)
  addStyle(wb, "Dashboard", createStyle(numFmt = "0.00%"), rows = 10:(9 + nrow(response_export)), cols = 9, gridExpand = TRUE, stack = TRUE)

  verification_summary <- result$verification %>% count(Status, name = "Checks")
  writeDataTable(wb, "Dashboard", verification_summary, startRow = 17, startCol = 1, tableStyle = "TableStyleMedium9")
  writeData(wb, "Dashboard", "Case-study reference agreement", 16, 1)
  addStyle(wb, "Dashboard", createStyle(textDecoration = "bold", fontColour = green, fontSize = 12), rows = 16, cols = 1)
  freezePane(wb, "Dashboard", firstActiveRow = 3)

  settings_df <- data.frame(Parameter = names(result$settings), Value = unlist(result$settings), stringsAsFactors = FALSE)
  posterior_df <- result$policy_outputs$posterior
  payoff_df <- result$operational$payoffs %>%
    left_join(obj$data$Schedules[, c("ScheduleID", "ScheduleName")], by = "ScheduleID") %>%
    left_join(obj$data$Actions[, c("ActionID", "ActionName")], by = "ActionID")

  add_result_sheet(wb, "Run Summary", data.frame(
    Metric = c("Objective", "ExpectedCost", "CostBudget", "ConditionalEntropy", "EntropyFloor", "PolicyProbabilitySum"),
    Value = c(result$solution$objective, result$solution$expected_cost, result$settings$CostBudget,
              result$solution$entropy, result$settings$EntropyFloor, sum(result$solution$x))
  ), "ERIS run summary", "Primary mathematical controls for equations (29)-(36).")
  add_result_sheet(wb, "Optimized Policy", policy_export, "Optimized mixed resupply policy", "Schedule probabilities x_s and schedule costs c_s.")
  add_result_sheet(wb, "Threat Response", response_export, "Observation-contingent adversarial response", "Best response after each noisy observation; losses are conditional when p_o > 0.")
  add_result_sheet(wb, "Posterior Beliefs", posterior_df, "Adversarial posterior beliefs", "P(G=g | O=o), derived from equations (25)-(26).")
  add_result_sheet(wb, "Payoff Matrix", payoff_df, "Risk-adjusted payoff matrix", "Mean loss, VaR, CVaR and L_sa from equations (18)-(22).")
  add_result_sheet(wb, "Scenario Losses", result$operational$scenario_losses, "Scenario-level operational losses", "Transparent decomposition into demand, reserve, platform and cargo loss.")
  add_result_sheet(wb, "Inventory Detail", result$operational$inventory_detail, "Realized inventory recourse", "Beginning inventory, realized deliveries, demand, unmet demand, diversion and ending inventory.")
  add_result_sheet(wb, "Service Summary", result$policy_outputs$service_summary, "Policy-weighted sustainment service", "Expected service by island, commodity and period under adaptive interdiction.")
  add_result_sheet(wb, "Frontier", result$frontier$summary, "Loss-cost-unpredictability frontier", "Objective response to increasing conditional-entropy requirements.", "Status")
  add_result_sheet(wb, "Schedule Audit", result$audits$schedule_audit, "Pure schedule feasibility audit", "Every positive-probability schedule must satisfy equations (1)-(9).")
  add_result_sheet(wb, "Mission Audit", result$audits$mission_audit, "Mission payload audit", "Weight and volume feasibility under equations (2)-(3).")
  add_result_sheet(wb, "Resource Audit", result$audits$resource_audit, "Time-indexed resource audit", "Platform, port, airfield and handling capacity audit under equation (4).")
  add_result_sheet(wb, "Depot Audit", result$audits$depot_audit, "Cumulative depot-supply audit", "Cumulative outbound quantities versus availability under equation (5).")
  add_result_sheet(wb, "Planned Inventory", result$audits$planned_inventory, "Nominal inventory audit", "Forecast inventory trajectory under equations (6)-(7).")
  add_result_sheet(wb, "Verification", result$verification, "Reference agreement", "PASS indicates numerical agreement with the embedded benchmark; response actions within the reported tolerance are treated as operational ties.", "Status")
  add_result_sheet(wb, "Settings Used", settings_df, "Settings used", "Parameters applied to this computational run.")
  add_result_sheet(wb, "Input Provenance", data.frame(
    Field = c("InputWorkbook", "ApplicationVersion", "GeneratedAt", "Model", "WorkbookPackageValidation"),
    Value = c(obj$name, ERIS_APP_VERSION, format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "ERIS equations (1)-(36)", "All OOXML parts, relationships and content types validated")
  ), "Input and model provenance", "Archived application and workbook provenance.")

  openxlsx_file <- tempfile("eris_openxlsx_", fileext = ".xlsx")
  on.exit(unlink(openxlsx_file, force = TRUE), add = TRUE)
  saveWorkbook(wb, openxlsx_file, overwrite = TRUE)
  finalize_eris_xlsx(openxlsx_file, file)
  invisible(file)
}

# =============================================================================
# 8. UI helpers and analytical graphics
# =============================================================================

metric_card <- function(icon_name, title, value, subtitle, color = "#1F4E79") {
  div(
    class = "metric-card", style = paste0("border-top:4px solid ", color, ";"),
    div(class = "metric-icon", icon(icon_name)),
    div(class = "metric-title", title),
    div(class = "metric-value", value),
    div(class = "metric-subtitle", subtitle)
  )
}

viz_card <- function(...) div(class = "viz-card", ...)

plot_text_color <- function(dark = FALSE) if (isTRUE(dark)) "#E5E7EB" else "#102A43"

eris_plot_theme <- function(dark = FALSE, rotate_x = FALSE, legend_bottom = FALSE) {
  th <- theme_minimal(base_size = 12.5) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = if (dark) "#94A3B8" else "#627D98"),
      axis.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
  if (rotate_x) th <- th + theme(axis.text.x = element_text(angle = 25, hjust = 1))
  if (legend_bottom) th <- th + theme(legend.position = "bottom")
  if (isTRUE(dark)) {
    th <- th + theme(
      plot.background = element_rect(fill = "#111827", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#334155"),
      text = element_text(color = "#E5E7EB"),
      axis.text = element_text(color = "#CBD5E1"),
      axis.title = element_text(color = "#E5E7EB"),
      plot.title = element_text(color = "#F8FAFC"),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.key = element_rect(fill = "#111827", color = NA),
      legend.text = element_text(color = "#E5E7EB"),
      legend.title = element_text(color = "#E5E7EB")
    )
  }
  th
}

eris_dt <- function(data, page_length = 12, digits = 4) {
  data <- excel_safe(data)
  numeric <- names(data)[vapply(data, is.numeric, logical(1))]
  out <- datatable(
    data,
    extensions = c("Buttons", "Scroller"),
    options = list(
      scrollX = TRUE, pageLength = page_length, deferRender = TRUE,
      dom = "Bfrtip", buttons = c("copy", "csv"),
      lengthMenu = c(10, 25, 50, 100)
    ),
    rownames = FALSE,
    class = "stripe hover compact"
  )
  if (length(numeric) > 0) out <- formatRound(out, numeric, digits = digits)
  out
}

app_css <- "
body { background:#F4F7FB; font-family:'Inter','Aptos','Segoe UI',Arial,sans-serif; color:#102A43; }
.container-fluid { max-width:1920px; }
.hero { background:linear-gradient(135deg,#071C33 0%,#17365D 52%,#0E7490 100%); color:#fff; border-radius:22px; padding:24px 28px; box-shadow:0 14px 34px rgba(7,28,51,.24); }
.app-title { font-weight:850; color:#fff; margin:0; letter-spacing:-.3px; }
.app-subtitle { color:#D7E8F7; font-size:14px; margin-top:7px; max-width:920px; }
.status-pill { display:inline-block; padding:6px 10px; border-radius:999px; background:rgba(255,255,255,.12); color:#fff; font-weight:700; font-size:11px; margin:10px 5px 0 0; border:1px solid rgba(255,255,255,.18); }
.well { background:#fff; border:1px solid #D9E2EC; border-radius:16px; box-shadow:0 5px 18px rgba(16,42,67,.07); }
.metric-card { background:#fff; border-radius:18px; padding:17px; margin-bottom:15px; box-shadow:0 7px 22px rgba(16,42,67,.09); min-height:132px; border:1px solid #E6EEF7; }
.metric-icon { float:right; color:#829AB1; font-size:25px; }
.metric-title { color:#52606D; font-size:11px; text-transform:uppercase; font-weight:800; letter-spacing:.8px; }
.metric-value { color:#102A43; font-size:27px; font-weight:850; margin-top:8px; line-height:1.1; }
.metric-subtitle { color:#627D98; font-size:12px; margin-top:7px; }
.viz-card { background:#fff; border:1px solid #D9E2EC; border-radius:18px; padding:17px; margin-bottom:18px; box-shadow:0 7px 22px rgba(16,42,67,.07); }
.help-box { background:#EEF6FA; border-left:5px solid #0E7490; padding:14px 15px; border-radius:11px; color:#334E68; }
.warning-box { background:#FFF8E6; border-left:5px solid #D97706; padding:14px 15px; border-radius:11px; color:#7C2D12; }
.success-box { background:#ECFDF5; border-left:5px solid #15803D; padding:14px 15px; border-radius:11px; color:#14532D; }
.small-muted { color:#D7E8F7; font-size:12px; }
.control-label { font-weight:700; color:#243B53; }
.nav-tabs > li > a { font-weight:700; }
.btn-primary { background:#17365D; border-color:#17365D; }
.btn-success { background:#15803D; border-color:#15803D; }
body.dark-mode { background:#090F1C; color:#E5E7EB; }
body.dark-mode .hero { background:linear-gradient(135deg,#020617 0%,#0F172A 58%,#075985 100%); }
body.dark-mode .well, body.dark-mode .metric-card, body.dark-mode .viz-card { background:#111827; border-color:#334155; box-shadow:0 7px 24px rgba(0,0,0,.34); }
body.dark-mode .metric-title, body.dark-mode .metric-subtitle, body.dark-mode .metric-icon { color:#94A3B8; }
body.dark-mode .metric-value { color:#F8FAFC; }
body.dark-mode .help-box { background:#0F172A; border-left-color:#38BDF8; color:#DBEAFE; }
body.dark-mode .warning-box { background:#1C1917; color:#FED7AA; }
body.dark-mode .success-box { background:#052E2B; color:#A7F3D0; }
body.dark-mode .nav-tabs > li > a { background:#0F172A; color:#CBD5E1; border-color:#334155; }
body.dark-mode .nav-tabs > li.active > a { background:#1E293B; color:#fff; border-color:#475569; }
body.dark-mode .form-control, body.dark-mode input, body.dark-mode textarea, body.dark-mode select { background:#0F172A !important; color:#E5E7EB !important; border-color:#475569 !important; }
body.dark-mode .control-label { color:#CBD5E1; }
body.dark-mode .dataTables_wrapper, body.dark-mode table.dataTable, body.dark-mode .dataTables_info, body.dark-mode .dataTables_length, body.dark-mode .dataTables_filter, body.dark-mode .paginate_button { color:#E5E7EB !important; }
body.dark-mode table.dataTable tbody tr { background-color:#111827 !important; }
"

ui <- fluidPage(
  theme = shinytheme("flatly"),
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML(app_css)),
    tags$script(HTML("Shiny.addCustomMessageHandler('toggleDarkMode', function(enabled){$('body').toggleClass('dark-mode', enabled);});"))
  ),
  br(),
  div(
    class = "hero",
    fluidRow(
      column(
        9,
        h2(class = "app-title", tagList(icon("ship"), " ERIS Decision Studio")),
        div(class = "app-subtitle",
            "Entropy-Regularized Island Sustainment: risk-aware, observation-contingent logistics optimization for contested multi-island resupply."),
        div(
          span(class = "status-pill", tagList(icon("route"), " feasible schedules")),
          span(class = "status-pill", tagList(icon("shield-alt"), " adaptive interdiction")),
          span(class = "status-pill", tagList(icon("chart-area"), " CVaR tail risk")),
          span(class = "status-pill", tagList(icon("random"), " conditional logistics entropy")),
          span(class = "status-pill", tagList(icon("balance-scale"), " convex ERIS master"))
        )
      ),
      column(
        3, align = "right", br(),
        checkboxInput("darkMode", "Dark mode", value = FALSE),
        tags$span(class = "small-muted", tagList(icon("flask"), paste0(" ERIS computational research platform v", ERIS_APP_VERSION)))
      )
    )
  ),
  br(),

  tabsetPanel(
    id = "mainTabs",
    tabPanel(
      title = tagList(icon("dashboard"), " Command Overview"), br(),
      fluidRow(
        column(3, uiOutput("cardStatus")),
        column(3, uiOutput("cardObjective")),
        column(3, uiOutput("cardEntropy")),
        column(3, uiOutput("cardCost"))
      ),
      fluidRow(
        column(6, viz_card(plotOutput("plotPolicy", height = "350px"))),
        column(6, viz_card(plotOutput("plotRiskMap", height = "350px")))
      ),
      fluidRow(
        column(7, viz_card(plotOutput("plotFrontier", height = "360px"))),
        column(5, viz_card(DTOutput("tableResponseOverview")))
      )
    ),

    tabPanel(
      title = tagList(icon("upload"), " Data & Controls"), br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fileInput("file", "Upload ERIS case workbook", accept = c(".xlsx")),
          actionButton("run", "Run ERIS computation", icon = icon("play"), class = "btn-primary", width = "100%"),
          br(), br(),
          downloadButton("downloadCase", "Download case-study input", class = "btn-info", style = "width:100%;"),
          hr(),
          numericInput("alpha", "CVaR confidence α", value = 0.80, min = 0.01, max = 0.99, step = 0.01),
          numericInput("lambda", "Risk-aversion λ", value = 0.35, min = 0, max = 10, step = 0.05),
          numericInput("costBudget", "Expected-cost ceiling", value = 105, min = 0, step = 1),
          numericInput("entropyFloor", "Conditional-entropy floor", value = 0.72, min = 0, max = 1, step = 0.01),
          selectInput("solver", "Solver", choices = c("AUTO", "CLARABEL", "ECOS", "SCS"), selected = "AUTO"),
          numericInput("frontierPoints", "Frontier points", value = 9, min = 3, max = 20, step = 1),
          numericInput("gridStep", "Fallback grid step", value = 0.01, min = 0.005, max = 0.20, step = 0.005),
          checkboxInput("computeFrontier", "Compute entropy frontier", value = TRUE)
        ),
        mainPanel(
          width = 9,
          uiOutput("solverNotice"), br(),
          div(
            class = "help-box",
            strong(tagList(icon("info-circle"), " ERIS workbook structure: ")),
            "The workbook contains pure schedules, missions, cargo plans, commodities, island inventories, demand scenarios, observation probabilities, weather factors and interdiction effects. Embedded expected-result sheets provide a reference-agreement benchmark."
          ),
          br(),
          tabsetPanel(
            tabPanel("Input summary", br(), DTOutput("tableInputSummary")),
            tabPanel("Schedules", br(), DTOutput("tableInputSchedules")),
            tabPanel("Missions", br(), DTOutput("tableInputMissions")),
            tabPanel("Cargo plan", br(), DTOutput("tableInputCargo")),
            tabPanel("Scenarios", br(), DTOutput("tableInputScenarios")),
            tabPanel("Observation channel", br(), DTOutput("tableInputChannel")),
            tabPanel("Demand", br(), DTOutput("tableInputDemand"))
          )
        )
      )
    ),

    tabPanel(
      title = tagList(icon("random"), " Policy & Entropy"), br(),
      fluidRow(
        column(6, viz_card(plotOutput("plotPolicyDetailed", height = "380px"))),
        column(6, viz_card(plotOutput("plotPosterior", height = "380px")))
      ),
      fluidRow(
        column(6, viz_card(DTOutput("tablePolicy"))),
        column(6, viz_card(DTOutput("tablePosterior")))
      ),
      viz_card(plotOutput("plotFrontierPolicy", height = "410px"))
    ),

    tabPanel(
      title = tagList(icon("crosshairs"), " Threat Response"), br(),
      fluidRow(
        column(6, viz_card(plotOutput("plotActionHeatmap", height = "400px"))),
        column(6, viz_card(plotOutput("plotObservationLoss", height = "400px")))
      ),
      fluidRow(
        column(6, viz_card(DTOutput("tableResponse"))),
        column(6, viz_card(DTOutput("tablePayoffs")))
      )
    ),

    tabPanel(
      title = tagList(icon("boxes"), " Sustainment Risk"), br(),
      fluidRow(
        column(6, viz_card(plotOutput("plotServiceHeatmap", height = "410px"))),
        column(6, viz_card(plotOutput("plotLossDecomposition", height = "410px")))
      ),
      fluidRow(
        column(6, viz_card(plotOutput("plotRiskProfile", height = "390px"))),
        column(6, viz_card(DTOutput("tableService")))
      ),
      viz_card(DTOutput("tableScenarioLosses"))
    ),

    tabPanel(
      title = tagList(icon("check-double"), " Feasibility Audit"), br(),
      fluidRow(
        column(4, uiOutput("cardFeasibleSchedules")),
        column(4, uiOutput("cardMissionSlack")),
        column(4, uiOutput("cardVerification"))
      ),
      tabsetPanel(
        tabPanel("Schedule audit", br(), DTOutput("tableScheduleAudit")),
        tabPanel("Mission payload", br(), DTOutput("tableMissionAudit")),
        tabPanel("Resource capacity", br(), DTOutput("tableResourceAudit")),
        tabPanel("Depot supply", br(), DTOutput("tableDepotAudit")),
        tabPanel("Planned inventory", br(), DTOutput("tablePlannedInventory")),
        tabPanel("Reference verification", br(), DTOutput("tableVerification"))
      )
    ),

    tabPanel(
      title = tagList(icon("download"), " Export"), br(),
      fluidRow(
        column(
          5,
          viz_card(
            h4("Export auditable ERIS results"),
            p("The result workbook contains a command dashboard, optimized policy, observation-contingent best responses, posterior beliefs, CVaR payoffs, scenario-loss decomposition, inventory trajectories, service levels, frontier results, feasibility audits and reference-agreement checks."),
            downloadButton("downloadResults", "Download ERIS results (.xlsx)", class = "btn-success", style = "width:100%;")
          )
        ),
        column(
          7,
          div(
            class = "help-box",
            strong(tagList(icon("clipboard-check"), " Verification workflow: ")),
            "1) download or upload the supplied ERIS case-study workbook; 2) run the computation using its embedded parameters; 3) confirm that all reference checks display PASS; 4) export the result workbook; and 5) return that output workbook for an additional independent reconciliation."
          ),
          br(),
          uiOutput("exportStatus")
        )
      )
    )
  )
)

# =============================================================================
# 9. Shiny server
# =============================================================================

adaptive_component_summary <- function(result) {
  m <- result$matrices
  sol <- result$solution
  losses <- result$operational$scenario_losses
  scenarios <- unique(losses[, c("ScenarioID", "ScenarioProbability")])
  Qs <- m$Q %*% m$A
  rows <- list()
  for (s in seq_along(m$schedule_ids)) {
    for (o in seq_along(m$observation_ids)) {
      aid <- sol$best_action[o]
      obs_weight <- sol$x[s] * Qs[o, s]
      if (obs_weight <= EPS) next
      for (w in seq_len(nrow(scenarios))) {
        r <- losses[
          losses$ScheduleID == m$schedule_ids[s] &
            losses$ActionID == aid &
            losses$ScenarioID == scenarios$ScenarioID[w],
          , drop = FALSE
        ]
        if (nrow(r) != 1) next
        r$Weight <- obs_weight * scenarios$ScenarioProbability[w]
        rows[[length(rows) + 1]] <- r
      }
    }
  }
  bind_rows(rows) %>%
    summarise(
      DemandLoss = sum(Weight * DemandLoss),
      ReserveLoss = sum(Weight * ReserveLoss),
      PlatformLoss = sum(Weight * PlatformLoss),
      CargoLoss = sum(Weight * CargoLoss)
    ) %>%
    pivot_longer(everything(), names_to = "Component", values_to = "ExpectedLoss")
}

server <- function(input, output, session) {
  rv <- reactiveValues(input = NULL, result = NULL, error = NULL, running = FALSE)

  observeEvent(input$darkMode, {
    session$sendCustomMessage("toggleDarkMode", isTRUE(input$darkMode))
  }, ignoreNULL = FALSE)

  output$solverNotice <- renderUI({
    if (CVXR_AVAILABLE) {
      div(
        class = "success-box",
        strong(tagList(icon("check-circle"), " Exact convex solver available. ")),
        paste("Installed exponential-cone solvers:", paste(CVXR::installed_solvers(), collapse = ", "))
      )
    } else {
      div(
        class = "warning-box",
        strong(tagList(icon("exclamation-triangle"), " CVXR is not installed. ")),
        "The application can run a deterministic approximate simplex-grid fallback for small cases, but publication-grade verification requires CVXR with ECOS, SCS or Clarabel. Run install_eris_packages.R."
      )
    }
  })

  observeEvent(input$file, {
    req(input$file$datapath)
    tryCatch({
      obj <- read_eris_workbook(input$file$datapath, input$file$name)
      rv$input <- obj
      rv$result <- NULL
      rv$error <- NULL
      updateNumericInput(session, "alpha", value = setting_num(obj$settings, "Alpha", input$alpha))
      updateNumericInput(session, "lambda", value = setting_num(obj$settings, "Lambda", input$lambda))
      updateNumericInput(session, "costBudget", value = setting_num(obj$settings, "CostBudget", input$costBudget))
      updateNumericInput(session, "entropyFloor", value = setting_num(obj$settings, "EntropyFloor", input$entropyFloor))
      updateNumericInput(session, "frontierPoints", value = setting_num(obj$settings, "FrontierPoints", input$frontierPoints))
      preferred <- toupper(setting_chr(obj$settings, "Solver", "AUTO"))
      if (preferred %in% c("AUTO", "CLARABEL", "ECOS", "SCS")) updateSelectInput(session, "solver", selected = preferred)
      showNotification("ERIS workbook loaded and validated.", type = "message", duration = 4)
    }, error = function(e) {
      rv$input <- NULL
      rv$result <- NULL
      rv$error <- conditionMessage(e)
      showNotification(rv$error, type = "error", duration = NULL)
    })
  })

  observeEvent(input$run, {
    req(rv$input)
    rv$running <- TRUE
    rv$error <- NULL
    on.exit(rv$running <- FALSE, add = TRUE)
    withProgress(message = "Running ERIS equations (1)-(36)...", value = 0, {
      ans <- tryCatch({
        incProgress(0.10, detail = "Auditing pure schedules")
        overrides <- list(
          alpha = input$alpha,
          lambda = input$lambda,
          cost_budget = input$costBudget,
          entropy_floor = input$entropyFloor,
          solver = input$solver,
          frontier_points = input$frontierPoints,
          grid_step = input$gridStep
        )
        incProgress(0.18, detail = "Evaluating inventory and interdiction scenarios")
        result <- compute_eris(rv$input, overrides, include_frontier = isTRUE(input$computeFrontier))
        incProgress(0.62, detail = "Finalizing policy, diagnostics and verification")
        result
      }, error = function(e) {
        rv$error <- conditionMessage(e)
        NULL
      })
      rv$result <- ans
    })
    if (is.null(rv$result)) {
      showNotification(rv$error %||% "ERIS computation failed.", type = "error", duration = NULL)
    } else {
      showNotification("ERIS computation completed.", type = "message", duration = 5)
    }
  })

  input_summary <- reactive({
    req(rv$input)
    d <- rv$input$data
    data.frame(
      Entity = c(
        "Schedules", "Missions", "Cargo-plan rows", "Islands", "Commodities",
        "Scenarios", "Interdiction actions", "Observations", "Demand rows"
      ),
      Count = c(
        nrow(d$Schedules), nrow(d$Missions), nrow(d$CargoPlan), nrow(d$Islands),
        nrow(d$Commodities), nrow(d$Scenarios), nrow(d$Actions),
        nrow(d$Observations), nrow(d$Demand)
      )
    )
  })

  output$tableInputSummary <- renderDT({ req(rv$input); eris_dt(input_summary(), 15, 0) })
  output$tableInputSchedules <- renderDT({ req(rv$input); eris_dt(rv$input$data$Schedules) })
  output$tableInputMissions <- renderDT({ req(rv$input); eris_dt(rv$input$data$Missions) })
  output$tableInputCargo <- renderDT({ req(rv$input); eris_dt(rv$input$data$CargoPlan) })
  output$tableInputScenarios <- renderDT({ req(rv$input); eris_dt(rv$input$data$Scenarios) })
  output$tableInputChannel <- renderDT({ req(rv$input); eris_dt(rv$input$data$ObservationChannel) })
  output$tableInputDemand <- renderDT({ req(rv$input); eris_dt(rv$input$data$Demand, 20) })

  output$cardStatus <- renderUI({
    if (is.null(rv$result)) {
      metric_card("hourglass-half", "Status", "Awaiting run", "Load the ERIS case workbook", "#64748B")
    } else {
      metric_card("check-circle", "Status", rv$result$settings$SolverStatus,
                  paste("Solver:", rv$result$settings$SolverUsed), "#15803D")
    }
  })
  output$cardObjective <- renderUI({
    value <- if (is.null(rv$result)) "—" else sprintf("%.2f", rv$result$solution$objective)
    metric_card("bullseye", "Risk-adjusted loss", value, "ERIS objective Z", "#B45309")
  })
  output$cardEntropy <- renderUI({
    if (is.null(rv$result)) {
      value <- "—"; subtitle <- "Residual signature uncertainty"
    } else {
      value <- sprintf("%.3f", rv$result$solution$entropy)
      subtitle <- paste0("Required ≥ ", sprintf("%.3f", rv$result$settings$EntropyFloor))
    }
    metric_card("random", "Conditional entropy", value, subtitle, "#7C3AED")
  })
  output$cardCost <- renderUI({
    if (is.null(rv$result)) {
      value <- "—"; subtitle <- "Expected operating cost"
    } else {
      value <- sprintf("%.2f", rv$result$solution$expected_cost)
      subtitle <- paste0("Ceiling ≤ ", sprintf("%.2f", rv$result$settings$CostBudget))
    }
    metric_card("coins", "Expected cost", value, subtitle, "#0E7490")
  })
  output$cardFeasibleSchedules <- renderUI({
    if (is.null(rv$result)) return(metric_card("route", "Feasible schedules", "—", "Equations (1)-(9)", "#64748B"))
    a <- rv$result$audits$schedule_audit
    metric_card("route", "Feasible schedules", paste0(sum(a$OverallFeasible), "/", nrow(a)),
                "All pure schedules independently admissible", "#15803D")
  })
  output$cardMissionSlack <- renderUI({
    if (is.null(rv$result)) return(metric_card("weight-hanging", "Minimum payload slack", "—", "Weight and volume", "#64748B"))
    a <- rv$result$audits$mission_audit
    value <- min(c(a$WeightSlack, a$VolumeSlack), na.rm = TRUE)
    metric_card("weight-hanging", "Minimum payload slack", sprintf("%.2f", value),
                "Across weight and volume capacities", ifelse(value >= 0, "#15803D", "#B91C1C"))
  })
  output$cardVerification <- renderUI({
    if (is.null(rv$result)) return(metric_card("clipboard-check", "Reference checks", "—", "Reference agreement", "#64748B"))
    v <- rv$result$verification
    metric_card("clipboard-check", "Reference checks", paste0(sum(v$Status == "PASS"), "/", nrow(v)),
                ifelse(all(v$Status == "PASS"), "All embedded checks passed", "Review CHECK rows"),
                ifelse(all(v$Status == "PASS"), "#15803D", "#B91C1C"))
  })

  output$plotPolicy <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$policy %>% arrange(Probability)
    ggplot(df, aes(x = reorder(ScheduleName, Probability), y = Probability, fill = PatternID)) +
      geom_col(width = 0.68) +
      geom_text(aes(label = percent(Probability, accuracy = 0.1)), hjust = -0.08,
                fontface = "bold", color = plot_text_color(input$darkMode)) +
      coord_flip(ylim = c(0, max(df$Probability) * 1.20), clip = "off") +
      scale_y_continuous(labels = percent_format()) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Optimized resupply policy", subtitle = "Probability assigned to each feasible pure schedule", x = NULL, y = "Selection probability", fill = "Pattern") +
      eris_plot_theme(input$darkMode, legend_bottom = TRUE)
  })

  output$plotPolicyDetailed <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$policy %>% arrange(Probability)
    ggplot(df, aes(x = reorder(ScheduleName, Probability), y = Probability, fill = PatternID)) +
      geom_col(width = 0.68) +
      geom_text(aes(label = percent(Probability, accuracy = 0.1)), hjust = -0.08,
                fontface = "bold", color = plot_text_color(input$darkMode)) +
      coord_flip(ylim = c(0, max(df$Probability) * 1.20), clip = "off") +
      scale_y_continuous(labels = percent_format()) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Optimized resupply policy", subtitle = "Probability assigned to each feasible pure schedule", x = NULL, y = "Selection probability", fill = "Pattern") +
      eris_plot_theme(input$darkMode, legend_bottom = TRUE)
  })

  output$plotRiskMap <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$schedule_performance %>%
      left_join(rv$result$audits$schedule_costs[, c("ScheduleID", "ScheduleCost")], by = "ScheduleID")
    ggplot(df, aes(x = ScheduleCost, y = WorstActionLoss, size = Probability, color = PatternID, label = ScheduleID)) +
      geom_point(alpha = 0.85) +
      geom_text(vjust = -1.2, fontface = "bold", show.legend = FALSE) +
      scale_size_continuous(labels = percent_format(), range = c(5, 14)) +
      scale_color_brewer(palette = "Dark2") +
      labs(title = "Cost–risk allocation map", subtitle = "Bubble size represents optimized policy probability", x = "Schedule cost", y = "Worst risk-adjusted action loss", color = "Pattern", size = "Policy") +
      eris_plot_theme(input$darkMode, legend_bottom = TRUE)
  })

  output$plotFrontier <- renderPlot({
    req(rv$result)
    df <- rv$result$frontier$summary %>% filter(is.finite(Objective))
    validate(need(nrow(df) > 0, "Frontier was not requested or no feasible points were returned."))
    ggplot(df, aes(x = AchievedEntropy, y = Objective)) +
      geom_line(color = "#0E7490", linewidth = 1.2) +
      geom_point(aes(color = ExpectedCost), size = 3.4) +
      geom_vline(xintercept = rv$result$settings$EntropyFloor, linetype = "dashed", color = "#7C3AED") +
      scale_color_viridis_c(option = "C") +
      labs(title = "Loss–unpredictability efficient frontier", subtitle = "Dashed line: selected entropy requirement", x = "Achieved normalized conditional entropy", y = "Risk-adjusted ERIS objective", color = "Expected cost") +
      eris_plot_theme(input$darkMode, legend_bottom = TRUE)
  })

  output$plotPosterior <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$posterior
    ggplot(df, aes(x = PatternID, y = ObservationID, fill = PosteriorProbability)) +
      geom_tile(color = "white") +
      geom_text(aes(label = sprintf("%.2f", PosteriorProbability), color = PosteriorProbability > 0.55), fontface = "bold", show.legend = FALSE) +
      scale_color_manual(values = c("FALSE" = "#102A43", "TRUE" = "white")) +
      scale_fill_gradient(limits = c(0, 1), low = "#F0F9FF", high = "#075985") +
      labs(title = "Adversarial posterior pattern beliefs", subtitle = "P(G = g | O = o)", x = "Targetable pattern", y = "Observation", fill = "Posterior") +
      eris_plot_theme(input$darkMode)
  })

  output$plotFrontierPolicy <- renderPlot({
    req(rv$result)
    df <- rv$result$frontier$policies
    validate(need(nrow(df) > 0, "Frontier policy paths were not computed."))
    ggplot(df, aes(x = EntropyFloor, y = Probability, fill = ScheduleID)) +
      geom_area(position = "stack", alpha = 0.9) +
      scale_y_continuous(labels = percent_format()) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Policy composition along the entropy frontier", subtitle = "How the mixed resupply policy changes as concealment requirements increase", x = "Required conditional entropy", y = "Schedule probability", fill = "Schedule") +
      eris_plot_theme(input$darkMode, legend_bottom = TRUE)
  })

  output$plotActionHeatmap <- renderPlot({
    req(rv$result)
    df <- as.data.frame(as.table(rv$result$solution$joint_action), stringsAsFactors = FALSE)
    names(df) <- c("ObservationID", "ActionID", "JointWeightedLoss")
    best <- rv$result$policy_outputs$response[, c("ObservationID", "BestActionID")]
    df <- df %>% left_join(best, by = "ObservationID") %>% mutate(IsBest = ActionID == BestActionID)
    ggplot(df, aes(x = ActionID, y = ObservationID, fill = JointWeightedLoss)) +
      geom_tile(aes(color = IsBest), linewidth = 1.1) +
      geom_text(aes(label = sprintf("%.1f", JointWeightedLoss)), fontface = "bold") +
      scale_color_manual(values = c("FALSE" = "white", "TRUE" = "#DC2626"), guide = "none") +
      scale_fill_gradient(low = "#EFF6FF", high = "#B91C1C") +
      labs(title = "Observation–action loss surface", subtitle = "Red outline identifies the adversary's best response", x = "Interdiction action", y = "Observation", fill = "Joint loss") +
      eris_plot_theme(input$darkMode)
  })

  output$plotObservationLoss <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$response
    ggplot(df, aes(x = ObservationName, y = ConditionalExpectedLoss, fill = ActionName)) +
      geom_col(width = 0.68) +
      geom_text(aes(label = sprintf("%.1f", ConditionalExpectedLoss)), vjust = -0.35,
                fontface = "bold", color = plot_text_color(input$darkMode)) +
      coord_cartesian(ylim = c(0, max(df$ConditionalExpectedLoss) * 1.15), clip = "off") +
      labs(title = "Conditional loss after adversarial observation", subtitle = "Loss conditional on each surveillance outcome", x = NULL, y = "Conditional risk-adjusted loss", fill = "Best response") +
      eris_plot_theme(input$darkMode, rotate_x = TRUE, legend_bottom = TRUE)
  })

  output$plotServiceHeatmap <- renderPlot({
    req(rv$result)
    df <- rv$result$policy_outputs$service_summary %>%
      mutate(Cell = paste(IslandName, CommodityName, sep = " — "))
    ggplot(df, aes(x = factor(Period), y = Cell, fill = ServiceLevel)) +
      geom_tile(color = "white") +
      geom_text(aes(label = percent(ServiceLevel, accuracy = 0.1)), color = "#000000", fontface = "bold", show.legend = FALSE) +
      scale_fill_gradient2(limits = c(0, 1), low = "#B91C1C", mid = "#FDE68A", high = "#15803D", midpoint = 0.85) +
      labs(title = "Policy-weighted sustainment service", subtitle = "Expected fraction of demand satisfied", x = "Period", y = NULL, fill = "Service") +
      eris_plot_theme(input$darkMode)
  })

  output$plotLossDecomposition <- renderPlot({
    req(rv$result)
    df <- adaptive_component_summary(rv$result)
    labels <- c(DemandLoss = "Demand shortage", ReserveLoss = "Terminal reserve", PlatformLoss = "Platform loss", CargoLoss = "Cargo loss")
    df$Component <- factor(labels[df$Component], levels = rev(unname(labels)))
    ggplot(df, aes(x = Component, y = ExpectedLoss, fill = Component)) +
      geom_col(width = 0.68, show.legend = FALSE) +
      geom_text(aes(label = sprintf("%.1f", ExpectedLoss)), hjust = -0.08,
                fontface = "bold", color = plot_text_color(input$darkMode)) +
      coord_flip(ylim = c(0, max(df$ExpectedLoss) * 1.18), clip = "off") +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Adaptive-policy expected loss decomposition", subtitle = "Scenario, policy and observation weighted", x = NULL, y = "Expected operational loss") +
      eris_plot_theme(input$darkMode)
  })

  output$plotRiskProfile <- renderPlot({
    req(rv$result)
    df <- rv$result$operational$payoffs %>%
      left_join(rv$input$data$Schedules[, c("ScheduleID", "ScheduleName")], by = "ScheduleID") %>%
      pivot_longer(c(MeanLoss, CVaR), names_to = "RiskMeasure", values_to = "Loss")
    ggplot(df, aes(x = ScheduleName, y = Loss, color = RiskMeasure, group = interaction(ActionID, RiskMeasure))) +
      geom_point(size = 2.5, alpha = 0.8) +
      facet_wrap(~ActionID, nrow = 1) +
      scale_color_manual(values = c(MeanLoss = "#0E7490", CVaR = "#B91C1C"), labels = c(MeanLoss = "Mean loss", CVaR = "CVaR")) +
      labs(title = "Mean and tail-risk profiles", subtitle = paste0("CVaR confidence α = ", rv$result$settings$Alpha), x = NULL, y = "Loss", color = "Risk measure") +
      eris_plot_theme(input$darkMode, rotate_x = TRUE, legend_bottom = TRUE)
  })

  output$tableResponseOverview <- renderDT({ req(rv$result); eris_dt(rv$result$policy_outputs$response, 8) })
  output$tablePolicy <- renderDT({ req(rv$result); eris_dt(rv$result$policy_outputs$policy, 10) })
  output$tablePosterior <- renderDT({ req(rv$result); eris_dt(rv$result$policy_outputs$posterior, 16) })
  output$tableResponse <- renderDT({ req(rv$result); eris_dt(rv$result$policy_outputs$response, 10) })
  output$tablePayoffs <- renderDT({ req(rv$result); eris_dt(rv$result$operational$payoffs, 20) })
  output$tableService <- renderDT({ req(rv$result); eris_dt(rv$result$policy_outputs$service_summary, 20) })
  output$tableScenarioLosses <- renderDT({ req(rv$result); eris_dt(rv$result$operational$scenario_losses, 25) })
  output$tableScheduleAudit <- renderDT({ req(rv$result); eris_dt(rv$result$audits$schedule_audit, 15) })
  output$tableMissionAudit <- renderDT({ req(rv$result); eris_dt(rv$result$audits$mission_audit, 20) })
  output$tableResourceAudit <- renderDT({ req(rv$result); eris_dt(rv$result$audits$resource_audit, 20) })
  output$tableDepotAudit <- renderDT({ req(rv$result); eris_dt(rv$result$audits$depot_audit, 25) })
  output$tablePlannedInventory <- renderDT({ req(rv$result); eris_dt(rv$result$audits$planned_inventory, 25) })
  output$tableVerification <- renderDT({ req(rv$result); eris_dt(rv$result$verification, 30, 6) })

  output$downloadCase <- downloadHandler(
    filename = function() "ERIS_Case_Study_Input.xlsx",
    content = function(file) {
      candidates <- c(
        file.path(getwd(), "ERIS_Case_Study_Input.xlsx"),
        file.path(getwd(), "ERIS_Decision_Studio", "ERIS_Case_Study_Input.xlsx")
      )
      source <- candidates[file.exists(candidates)][1]
      if (is.na(source)) stop("ERIS_Case_Study_Input.xlsx was not found beside the application script.")
      if (!file.copy(source, file, overwrite = TRUE)) stop("Could not copy the case-study workbook.")
    }
  )

  output$downloadResults <- downloadHandler(
    filename = function() paste0("ERIS_results_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      req(rv$result, rv$input)
      write_eris_results(rv$result, rv$input, file)
    }
  )

  output$exportStatus <- renderUI({
    if (is.null(rv$result)) {
      div(class = "warning-box", strong("No result is available yet. "), "Run the ERIS computation before exporting.")
    } else {
      checks <- rv$result$verification
      div(
        class = if (all(checks$Status == "PASS")) "success-box" else "warning-box",
        strong(if (all(checks$Status == "PASS")) "Ready for export. " else "Export available with verification warnings. "),
        paste(sum(checks$Status == "PASS"), "of", nrow(checks), "embedded reference checks passed.")
      )
    }
  })
}

if (!isTRUE(getOption("eris.no_launch", FALSE))) {
  shinyApp(ui = ui, server = server)
}
