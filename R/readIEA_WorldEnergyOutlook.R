#' Read in IEA World Energy Outlook Data
#'
#' @description Read in IEA World Energy Outlook data. Cells which the IEA reports as `n.a.`
#' are returned as `NA`.
#'
#' With subtype `"ExtendedData"` (default), read the WEO extended data files.
#'
#' With subtype `"InvestCosts"`, read power generation technology investment
#' cost assumptions (capital costs, US$ 2024/kW) for the years 2024, 2035 and 2050
#' from the Current Policies Scenario of
#' `WEO2025_PG_Assumptions_by_Scenario.xlsb`.
#'
#' @param subtype data subtype. Either "ExtendedData" or "InvestCosts"
#' @author Falk Benke, Simon Krogmann
#' @importFrom dplyr filter distinct group_by ungroup
#'
readIEA_WorldEnergyOutlook <- function(subtype = "ExtendedData") { # nolint: object_name_linter.

  if (subtype == "ExtendedData") {

    basePath <- file.path("2026", "WEO2026 extended data")

    data <- rbind(
      utils::read.csv2(
        file = file.path(basePath, "WEO2026_AnnexA_Extended_Data_Regions.csv"),
        sep = ","
      ) %>% dplyr::rename_all(tolower),
      utils::read.csv2(
        file = file.path(basePath, "WEO2026_Extended_Data_Supply_Refining_H2_Trade_Prices.csv"),
        sep = ","
      ) %>% dplyr::rename_all(tolower),
      utils::read.csv2(
        file = file.path(basePath, "WEO2026_Extended_Data_World.csv"),
        sep = ","
      ) %>% dplyr::rename_all(tolower),
      utils::read.csv2(
        file = file.path(basePath, "WEO2026_Extended_Data_Investment.csv"),
        sep = ","
      ) %>% dplyr::rename_all(tolower)
    ) %>%
      mutate(
        "value" = ifelse(.data$unit == "PJ", as.numeric(.data$value) / 1000, as.numeric(.data$value)),
        "unit" = ifelse(.data$unit == "PJ", "EJ", .data$unit),
        "variable" = paste0(.data$category, "-", .data$product, "-", .data$flow, " (", .data$unit, ")")
      ) %>%
      select("region", "year", "scenario", "variable", "value") %>%
      group_by(.data$region, .data$year, .data$scenario, .data$variable) %>%
      distinct() %>%
      ungroup()


    # investment data uses yearly ranges and needs special treatment
    # we currently don't read in cumulative investment spending, only annual average spending
    rangeData <- data %>%
      filter(
        is.na(suppressWarnings(as.numeric(.data$year))),
        grepl("Investment spending annual average", .data$variable)
      )

    # remove non-annual data
    data <- data %>%
      filter(!is.na(suppressWarnings(as.numeric(.data$year))))

    years <- as.numeric(unique(data$year))

    splitData <- data.frame()

    for (i in seq(1, nrow(rangeData))) {
      d <- rangeData[i, ]
      minY <- as.numeric(sub("-[0-9]{4}", "", d[, "year"]))
      maxY <- as.numeric(sub("[0-9]{4}-", "", d[, "year"]))
      y <- data.frame(year = seq(minY, maxY, 1), variable = d[, "variable"]) %>%
        filter(.data$year %in% years)
      splitData <- rbind(splitData, left_join(y, select(d, -2), by = "variable"))
    }

    x <- rbind(data, splitData) %>%
      as.magpie(temporal = 2, spatial = 1, datacol = 5) %>%
      magpiesort()

    return(x)

  } else if (subtype == "InvestCosts") {

    wb <- openxlsx2::wb_load("2025/complete/WEO2025_PG_Assumptions_by_Scenario.xlsb")

    # sheets of the workbook, named by the maintech name used in the output
    sheets <- c(
      Coal = "Coal",
      Gas = "Gas",
      CCS = "Fossil fuels equipped with CCUS",
      Nuclear = "Nuclear",
      Renewables = "Renewables"
    )

    # regions listed in the workbook
    fileRegions <- c("European Union", "United States", "Japan", "Russia", "China",
                     "India", "Middle East", "Africa", "Brazil")

    input <- do.call(rbind, lapply(names(sheets), function(maintech) {
      df <- as.matrix(openxlsx2::read_xlsx(wb, sheet = sheets[[maintech]],
        col_names = FALSE, na.strings = "n.a."
      ))

      # in the first two rows, scenario and metric names span multiple
      # (merged) columns, so missing values have to be filled forward
      header <- function(row) {
        x <- trimws(gsub("\n", " ", df[row, ], fixed = TRUE))
        zoo::na.locf(replace(x, x == "", NA_character_), na.rm = FALSE)
      }

      scenario <- header(1)
      metric <- header(2)
      year <- suppressWarnings(as.numeric(df[4, ]))

      # columns of the capital costs block of the Current Policies Scenario
      cols <- which(!is.na(year) & !is.na(scenario) & scenario == "Current Policies" &
                      !is.na(metric) & grepl("^Capital costs", metric))

      # technologies and their regions are listed in the first column,
      # tech name row followed by the rows of its regions
      labels <- trimws(df[, 1])
      isRegion <- labels %in% fileRegions
      techRows <- which(!is.na(labels) & labels != "" & !isRegion & seq_along(labels) > 4)

      do.call(rbind, lapply(seq_along(techRows), function(i) {
        row <- techRows[[i]]
        nextTech <- if (i < length(techRows)) techRows[[i + 1]] - 1 else nrow(df)
        rows <- (row + 1):nextTech
        rows <- rows[isRegion[rows]]
        tech <- labels[[row]]
        data.frame(
          maintech = maintech,
          tech = tech,
          region = rep(labels[rows], times = length(cols)),
          Year = rep(as.character(year[cols]), each = length(rows)),
          costs = as.numeric(unlist(df[rows, cols, drop = FALSE])),
          stringsAsFactors = FALSE
        )
      }))
    }))

    x <- as.magpie(input, spatial = 3, temporal = 4, datacol = 5)

    return(x)

  } else {
    stop("Not a valid subtype!")
  }

}
