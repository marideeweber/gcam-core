

agg_fill_color <- c("Corn Ethanol" = "#49a682",
                           "EV Adoption Trajectory" = "#a3a3a3",
                           "Fischer-Tropsch" = "#381A1B",
                           "Land Sharing" = "#6E65C3",
                           "Pop. & Econ. Growth" = "#183d42",
                           "Soybean HEFA" = "#edcb8c")

agg_fill_supply_color <- c(  # Corn Ethanol (blues/teals)
  # Corn (based on #49a682)
  "CornEth_gas_coef"  = "#8FCBB2",
  "CornEth_elec_coef" = "#6CB99A",
  "CornEth_DDGS"      = "#49A682",
  "CornEth_cost"      = "#2F7A5E",

  # Fischer-Tropsch (unchanged)
  "FT_coef" = "#805859",
  "FT_cost" = "#381A1B",

  # Land-use (based on #6E65C3)
  "LN1_forest_grass_crop_pasture" = "#C5C0E8",
  "LN2_forest_grass_crop"         = "#9B93D8",
  "LN2_man_unman_pasture"         = "#6E65C3",
  "LN3_crops"                     = "#4E45A8",
  "LN3_man_unman_forest"          = "#332B74",

  # Corn ETJ (same green family as Corn Ethanol)
  "CornETJ_gas_coef"  = "#A8DDA8",
  "CornETJ_elec_coef" = "#74C476",
  "CornETJ_cost"      = "#238B45",
  "CornETJ_h2_coef"   = "#41AB5D",
  "CornETJ_rcfe_coef" = "#006D2C",

  # Soybean RD - High (based on #EDCB8C)
  "soybean_rd_high_cost"       = "#8A6730",
  "soybean_rd_high_bmass_coef" = "#B88F4A",
  "soybean_rd_high_gas_coef"   = "#D8B66C",
  "soybean_rd_high_elec_coef"  = "#EDCB8C",
  "soybean_rd_high_h2_coef"    = "#F5DEB2",

  # Soybean RD - Low (same family, slightly lighter)
  "soybean_rd_low_cost"       = "#A85A1D",
  "soybean_rd_low_bmass_coef" = "#C96F1A",
  "soybean_rd_low_gas_coef"   = "#E88E2B",
  "soybean_rd_low_elec_coef"  = "#F2A541",
  "soybean_rd_low_h2_coef"    = "#F6C26B",

  "Other" = "#d6d6d6")


biofuel_tech_all_color <- c("Cellulosic Ethanol" = "#891E00",
                            "Corn Ethanol" = "#49a682",
                            "Corn Ethanol Jet Biofuel" = "#8FCBB2",
                            "Fischer-Tropsch Renewable Diesel" = "#381A1B",
                            "Fischer-Tropsch Jet Biofuel" = "#805859",
                            "Oilcrop Biodiesel" = "#006eff",
                            "Oilpalm Biodiesel" = "#07A115",
                            "Other Biodiesel" = "#000000",
                            "Rapeseed Biodiesel" = "#6E65C3",
                            "Rapeseed Jet Biofuel" = "#221d54",
                            "Soybean Biodiesel" = "#edcb8c",
                            "Soybean Jet Biofuel" = "#B88F4A",
                            "Sugar Cane Ethanol" = "#D81B60")

aviation_color <- c("Jet" = "#066330",
                    "Non-Jet" = "#e8b3f5")

param_color <- c(
  # Corn (based on #49a682)
  "Corn ethanol gas coefficient"  = "#8FCBB2",
  "Corn ethanol electricity coefficient" = "#6CB99A",
  "Corn ethanol DDGS production ratio"      = "#49A682",
  "Corn ethanol non-energy cost"      = "#2F7A5E",

  # Fischer-Tropsch (unchanged)
  "FT coefficient" = "#805859",
  "FT non-energy cost" = "#381A1B",

  # Land-use (based on #6E65C3)
  "Logit exponent for forest/grass/crop versus pasture" = "#C5C0E8",
  "Logit exponent for forest versus grass versus crop"         = "#9B93D8",
  "Logit exponent for managed pasture versus unmanaged pasture"         = "#6E65C3",
  "Logit exponent for crops"                     = "#4E45A8",
  "Logit exponent for managed forest versus unmanaged forest"          = "#332B74",

  # Corn ETJ (same green family as Corn Ethanol)
  "Corn ethanol-to-jet gas coefficient"  = "#A8DDA8",
  "Corn ethanol-to-jet electricity coefficient" = "#74C476",
  "Corn ethanol-to-jet non-energy cost"      = "#238B45",
  "Corn ethanol-to-jet H2 coefficient"   = "#41AB5D",
  "Corn ethanol-to-jet feedstock input/output coefficient" = "#006D2C",

  # Soybean RD - High (based on #EDCB8C)
  "Soybean HEFA-jet non-energy cost"       = "#8A6730",
  "Soybean HEFA-jet biomass coefficient" = "#B88F4A",
  "Soybean HEFA-jet gas coefficient"   = "#D8B66C",
  "Soybean HEFA-jet electricity coefficient"  = "#EDCB8C",
  "Soybean HEFA-jet H2 coefficient"    = "#F5DEB2",

  # Soybean RD - Low (same family, slightly lighter)
  "Soybean HEFA-RD non-energy cost"       = "#A85A1D",
  "Soybean HEFA-RD biomass coefficient" = "#C96F1A",
  "Soybean HEFA-RD gas coefficient"   = "#E88E2B",
  "Soybean HEFA-RD electricity coefficient"  = "#F2A541",
  "Soybean HEFA-RD H2 coefficient"    = "#F6C26B"
)




param_color_all <- c(
  "Population and economic growth" = "#183d42",
  "Ethanol blendwall constraint" = "#000000",
  "Share weights for electric light-duty vehicles" = "#a3a3a3",

  # Corn (based on #49a682)
  "Corn ethanol gas coefficient"  = "#8FCBB2",
  "Corn ethanol electricity coefficient" = "#6CB99A",
  "Corn ethanol DDGS production ratio"      = "#49A682",
  "Corn ethanol non-energy cost"      = "#2F7A5E",

  # Fischer-Tropsch (unchanged)
  "FT coefficient" = "#805859",
  "FT non-energy cost" = "#381A1B",

  # Land-use (based on #6E65C3)
  "Logit exponent for forest/grass/crop versus pasture" = "#C5C0E8",
  "Logit exponent for forest versus grass versus crop"         = "#9B93D8",
  "Logit exponent for managed pasture versus unmanaged pasture"         = "#6E65C3",
  "Logit exponent for crops"                     = "#4E45A8",
  "Logit exponent for managed forest versus unmanaged forest"          = "#332B74",

  # Corn ETJ (same green family as Corn Ethanol)
  "Corn ethanol-to-jet gas coefficient"  = "#A8DDA8",
  "Corn ethanol-to-jet electricity coefficient" = "#74C476",
  "Corn ethanol-to-jet non-energy cost"      = "#238B45",
  "Corn ethanol-to-jet H2 coefficient"   = "#41AB5D",
  "Corn ethanol-to-jet feedstock input/output coefficient" = "#006D2C",

  # Soybean RD - High (based on #EDCB8C)
  "Soybean HEFA-jet non-energy cost"       = "#8A6730",
  "Soybean HEFA-jet biomass coefficient" = "#B88F4A",
  "Soybean HEFA-jet gas coefficient"   = "#D8B66C",
  "Soybean HEFA-jet electricity coefficient"  = "#EDCB8C",
  "Soybean HEFA-jet H2 coefficient"    = "#F5DEB2",

  # Soybean RD - Low (same family, slightly lighter)
  "Soybean HEFA-RD non-energy cost"       = "#A85A1D",
  "Soybean HEFA-RD biomass coefficient" = "#C96F1A",
  "Soybean HEFA-RD gas coefficient"   = "#E88E2B",
  "Soybean HEFA-RD electricity coefficient"  = "#F2A541",
  "Soybean HEFA-RD H2 coefficient"    = "#F6C26B"
)
