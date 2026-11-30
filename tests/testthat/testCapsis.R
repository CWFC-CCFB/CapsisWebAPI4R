#'
#' Test for CAPSIS Web API
#' @author Mathieu Fortin - November 2026
#'

rm(list=ls())

library(CapsisWebAPI4R)

variantList <- CapsisGetVariantList()

test_that("Check if variant list is populated", {
  expect_equal("ARTEMIS" %in% variantList, T)
  expect_equal("ARTEMIS2014" %in% variantList, T)
  expect_equal("TRILLIUM" %in% variantList, T)
})


##### Artemis 2014 #####

variant <- "ARTEMIS2014"

speciesConiferous <- CapsisGetVariantSpecies(variant, "Coniferous")
speciesBroadleaved <- CapsisGetVariantSpecies(variant, "Broadleaved")
test_that("Check if coniferous and broadleaved species lists", {
  expect_equal(length(speciesBroadleaved), 23)
  expect_equal(length(speciesConiferous), 8)
})

variantFields <- CapsisGetVariantFields(variant)
test_that("Check variant fields", {
  expect_equal(nrow(variantFields) > 20, T)
})

outputRequestTypes <- CapsisGetOutputRequestTypes(variant)
test_that("Check output request type", {
  expect_equal("AliveVolume" %in% outputRequestTypes, T)
})

scope <- CapsisGetVariantScope(variant)
test_that("Check output request type", {
  expect_equal("VEG_POT" %in% names(scope), T)
})

outputRequestList <- CFSCommonGYModelWebAPI4R::new_OutputRequestList()
outputRequestList$addOutputRequest("AliveVolume", list(Coniferous = speciesConiferous, Broadleaved = speciesBroadleaved))

dataStratum <- CapsisWebAPI4R::STR_RE2_70

colnames(dataStratum) <- c("ManagStr", "PLOT", "LATITUDE", "LONGITUDE", "ALTITUDE", "ECOREGION", "TYPEECO", "SLOPE_CLASS",
                       "DRAINAGE_CLASS", "NO_ARBRE", "SPECIES", "TREESTATUS", "TREEDHPCM", "TREEHEIGHT", "TREEFREQ", "ANNEE_SOND")

df <- CapsisSimulate(dataStratum, outputRequestList, variant, 60, 2015, T, 100, "NoChange", "FMU")
ds <- df$dataSet
test_that("Check simulation results", {
  expect_equal(df$nbPlots, 40)
  expect_equal(nrow(ds), 14)
  expect_equal(max(ds$timeSinceInitialDateYr), 60)
})


##### Trillium #####

variant <- "TRILLIUM"

speciesConiferous <- CapsisGetVariantSpecies(variant, "Coniferous")
speciesBroadleaved <- CapsisGetVariantSpecies(variant, "Broadleaved")
test_that("Check if coniferous and broadleaved species lists", {
  expect_equal(length(speciesBroadleaved), 21)
  expect_equal(length(speciesConiferous), 9)
})

variantFields <- CapsisGetVariantFields(variant)
test_that("Check variant fields", {
  expect_equal(nrow(variantFields), 12)
})

outputRequestTypes <- CapsisGetOutputRequestTypes(variant)
test_that("Check output request type", {
  expect_equal("AliveVolume" %in% outputRequestTypes, T)
})

scope <- CapsisGetVariantScope(variant)
test_that("Check output request type", {
  expect_equal("Region" %in% names(scope), T)
})

outputRequestList <- CFSCommonGYModelWebAPI4R::new_OutputRequestList()
outputRequestList$addOutputRequest("AliveVolume", list(Coniferous = speciesConiferous, Broadleaved = speciesBroadleaved))

dataPlot <- CapsisWebAPI4R::TrilliumPlotExample

colnames(dataPlot) <- c("ManagStr", "PLOT", "LATITUDE", "LONGITUDE", "ALTITUDE", "SPECIES", "TREESTATUS", "TREEDHPCM", "TREEFREQ")

df <- CapsisSimulate(dataPlot, outputRequestList, variant, 15, 2015, T, 100, "NO_CHANGE", "FMU")
ds <- df$dataSet
test_that("Check simulation results", {
  expect_equal(df$nbPlots, 1)
  expect_equal(nrow(ds), 8)
  expect_equal(max(ds$timeSinceInitialDateYr), 15)
})
