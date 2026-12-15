#' Convert IEA World Energy Outlook Data
#'
#' @description for investment cost, the resulting data will not have NA, all missing data is filled by averages.
#'
#' @param x magclass object to be converted
#' @param subtype data subtype. Either "ExtendedData" or "InvestCosts"
#' @return For InvestCosts: magclass object in US$2017/kW
#' @author Falk Benke, Simon Krogmann
#'

convertIEA_WorldEnergyOutlook <- function(x, subtype = "ExtendedData") { # nolint: object_name_linter.

  if (subtype == "ExtendedData") {

    .removeNaRegions <- function(x) {
      remove <- magpply(x, function(y) all(is.na(y)), MARGIN = 1)
      return(x[!remove, , ])
    }

    mappingFull <-
      toolGetMapping("regionmappingIeaWorldEnergyOutlook.csv", type = "regional", where = "mrenergy")

    pe <- calcOutput("PE", aggregate = FALSE)

    .disaggregateRegions <- function(xIn, regionsIn) {
      x <- .removeNaRegions(xIn)

      regions <- intersect(regionsIn, getItems(x, dim = 1))

      if (length(regions) == 0) {
        return(toolCountryFill(x, fill = NA, verbosity = 2))
      }

      # ISO countries in x and the corresponding mapping
      ctry <- setdiff(getItems(x, dim = 1), regions)
      mappingCtry <-
        mappingFull[mappingFull$ISO3.code %in% ctry & mappingFull$Region_name %in% regions, ]

      # subtract country values in x from region values
      # e.g. USA from North America, if both are in data
      xSub <- x[mappingCtry$ISO3.code, , ]
      getItems(xSub, dim = 1) <- mappingCtry$Region_name
      x[unique(mappingCtry$Region_name), , ] <- x[unique(mappingCtry$Region_name), , ] - dimSums(xSub, dim = 3)

      # mapping of regions to ISO countries other than in ctry (i.e. other regions)
      otherCtry <- !mappingFull$ISO3.code %in% ctry & mappingFull$ISO3.code != "SUN"
      mappingRegions <- mappingFull[mappingFull$Region_name %in% regions & otherCtry, ]

      # regions fully covered by country values can be removed
      coveredRegions <- setdiff(regions, unique(mappingRegions$Region_name))

      if (length(coveredRegions) > 0) {
        x <- x[coveredRegions, , invert = TRUE]
        regions <- setdiff(regions, coveredRegions)
      }

      weight <- pe[mappingRegions$ISO3.code, 2014, "PE (EJ/yr)"]

      # disaggregation of other regions to ISO countries
      x2 <- toolAggregate(x[regions, , ], rel = mappingRegions, weight = weight)

      # ISO countries in x that do not need to be disaggregated
      x1 <- x[regions, , invert = TRUE]

      if (length(getItems(x1, dim = 1)) == 0) {
        return(toolCountryFill(x2, fill = NA, verbosity = 2))
      }

      # combine the two objects
      x <- mbind(x1, x2)
      x <- toolCountryFill(x, fill = NA, verbosity = 2)

      return(x)
    }

    # exclude all regions we don't want to disaggregate due to redundancies,
    # low relevance, or lack of accuracy
    xReg <- x[c(
      "Atlantic Basin", "East of Suez", "Japan and Korea", "Southeast Asia",
      "European Union", "World", "Advanced economies", "Emerging market and developing economies",
      "International Energy Agency", "OECD", "Non-OECD", "North Africa", "Sub-Saharan Africa",
      "Other Asia Pacific", "Other Europe", "Non-OPECplus", "OPECplus", "Other developing Asia",
      "Other Southeast Asia"
    ), , , invert = TRUE]

    # remove all-NA variables
    remove <- magpply(xReg, function(y) all(is.na(y)), MARGIN = 3)
    xReg <- xReg[, , !remove]

    # regions we disaggregate
    regions <- c(
      "Africa", "Asia Pacific", "Central and South America", "Europe",
      "Eurasia", "Middle East", "North America"
    )
    x1 <- xReg[regions, , ]

    # convert country names to ISO
    x2 <- xReg[regions, , , invert = TRUE]

    # remove International bunkers, as it is unclear how to assign them
    x2 <- x2["International bunkers", , , invert = TRUE]
    getItems(x2, dim = 1) <- toolCountry2isocode(getItems(x2, dim = 1), warn = TRUE)

    xReg <- mbind(x1, x2)

    xRegional <- NULL

    # disaggregate regions per variable
    for (v in getItems(xReg, dim = 3)) {
      xRegional <- mbind(
        xRegional,
        .disaggregateRegions(xIn = xReg[, , v], regionsIn = regions)
      )
    }

    xRegional <- toolFillEU34Countries(xRegional)

    x <- xRegional

  } else if (subtype == "InvestCosts") {

    .fillNaNames <- function(xIn) {
      missingValues <- is.na(xIn)
      if (sum(as.numeric(missingValues)) == 0) {
        return(xIn)
      }
      reported <- xIn
      reported[] <- 1
      reported[missingValues] <- 0
      meanOther <- dimSums(xIn, na.rm = TRUE, dim = 1) / dimSums(reported, dim = 1)
      meanOther[is.na(meanOther)] <- NA
      noNa <- xIn
      noNa[missingValues] <- 0
      return(noNa + meanOther * (1 - reported))
    }

    # mapping of all countries and their respective regions
    countries <- toolGetMapping("regionmappingH12.csv", where = "mappingfolder", type = "regional")
    euCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "EUR"], years = getYears(x), names = getNames(x))
    neuCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "NEU"], years = getYears(x), names = getNames(x))
    africaCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "SSA"], years = getYears(x), names = getNames(x))
    meaCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "MEA"], years = getYears(x), names = getNames(x))
    asiaCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "OAS"], years = getYears(x), names = getNames(x))
    cazCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "CAZ"], years = getYears(x), names = getNames(x))
    scAmericaCosts <-
      new.magpie(countries$CountryCode[countries$RegionCode == "LAM"], years = getYears(x), names = getNames(x))

    # "RUS" and "CHN" are excluded here, they come from the input data as regions below
    refCodes <- setdiff(countries$CountryCode[countries$RegionCode == "REF"], "RUS")
    chaCodes <- setdiff(countries$CountryCode[countries$RegionCode == "CHA"], "CHN")
    refCosts <- new.magpie(refCodes, years = getYears(x), names = getNames(x))
    chaCosts <- new.magpie(chaCodes, years = getYears(x), names = getNames(x))

    # technologies which some regions do not report ("n.a.") get the average of the regions
    # which report them, so that the reference values below are complete.
    # also to avoid NA in REMIND for this data
    x <- .fillNaNames(x)

    # countries without their own data get the investment costs of a reference region,
    # CAZ approximates the OECD average, CHA covers HKG, MAC and TWN
    euCosts[, , ] <- x["European Union", , ]
    neuCosts[, , ] <- 0.5 * x["European Union", , ] + 0.5 * x["Russia", , ]
    cazCosts[, , ] <- 0.34 * x["European Union", , ] + 0.33 * x["United States", , ] + 0.33 * x["Japan", , ]
    africaCosts[, , ] <- x["Africa", , ]
    meaCosts[, , ] <- x["Middle East", , ]
    asiaCosts[, , ] <- 0.5 * x["India", , ] + 0.5 * x["Japan", , ]
    scAmericaCosts[, , ] <- x["Brazil", , ]
    refCosts[, , ] <- x["Russia", , ]
    chaCosts[, , ] <- x["China", , ]

    # extracting proper countries from the region/country list in input data, as ISO codes
    xCountries <- x[c("European Union", "Middle East", "Africa"), , , invert = TRUE]
    getItems(xCountries, dim = 1) <- toolCountry2isocode(getItems(xCountries, dim = 1))

    # one magpie object with all countries
    x <- mbind(
      euCosts, neuCosts, cazCosts, africaCosts, meaCosts, asiaCosts, scAmericaCosts,
      refCosts, chaCosts, xCountries[c("BRA"), , invert = TRUE]
    )
    x <- toolCountryFill(x, fill = NA, verbosity = 2)

    # global because we do not care what it would have cost to build in 2017
    x <- GDPuc::toolConvertGDP(
      gdp = x,
      unit_in = "constant 2024 US$MER",
      unit_out = mrdrivers::toolGetUnitDollar(),
      replace_NAs = "with_USA",
      use_USA_cf_for_all = TRUE
    )

  } else {

    stop("Not a valid subtype!")

  }

  return(x)
}
