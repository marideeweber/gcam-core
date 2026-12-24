# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_energy_en_bio_calibration
#'
#' Construct XML data structure for \code{en_bio_calibration.xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{en_bio_calibration.xml}.
module_energy_en_bio_calibration <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "energy/biomass_agg_inputs",
             FILE = "energy/biomass_agg_output"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "en_bio_calibration.xml"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    biomass_agg_inputs <- get_data(all_data, "energy/biomass_agg_inputs")
    biomass_agg_output <- get_data(all_data, "energy/biomass_agg_output")

    # Process data to ensure consistency between sum of inputs to biomass_agg, and flow
    # from biomass_agg to total biomass
    total_bio_quantity <- filter(biomass_agg_output, input == "biomass_agg") %>%
      gather_years() %>%
      select(region, year, total = value)

    L221.StubTechProd_biomass <- biomass_agg_inputs %>%
      gather_years() %>%
      group_by(region, sector, subsector, year) %>%
      mutate(share = value / sum(value)) %>%
      ungroup() %>%
      left_join_error_no_match(total_bio_quantity,
                               by = c("region", "year")) %>%
      mutate(calOutputValue = round(total * share, digits = energy.DIGITS_CALOUTPUT)) %>%
      select(region, supplysector = sector, subsector, stub.technology = technology,
             year, calOutputValue) %>%
      mutate(share.weight.year = year,
             subs.share.weight = if_else(calOutputValue > 0, 1, 0),
             tech.share.weight = subs.share.weight)

    # ===================================================

    # Produce outputs
    create_xml("en_bio_calibration.xml") %>%
      add_xml_data(L221.StubTechProd_biomass, "StubTechProd") %>%
      add_precursors("energy/biomass_agg_inputs",
                     "energy/biomass_agg_output") ->
      en_bio_calibration.xml

    return_data(en_bio_calibration.xml)
  } else {
    stop("Unknown command")
  }
}
