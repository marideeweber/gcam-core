# Load all packages
library(plyr)
library(readr)
library(ggplot2)
library(devtools)
library(rgcam)
library(tidyr)
library(dplyr)
library(gcamdata)
library(directlabels)
library(rmap)
library(rpart) #CART
library(rpart.plot) #plotting CART
library(patchwork)

# Load all support functions into memory
source( "./color_schemes.R" ) # some predefined color schemes
# ============================================================================
PLOT_FOLDER <- paste(getwd(), "./Figures/", sep = "")

# Create the specified output directory inside the current working directory
dir.create(PLOT_FOLDER)


# ============================================================================
#### DEMAND Side Full SSP Ensemble ####
## Load an existing project
test <- loadProject('../data files/ensemble_sd_20260821.dat')
## Load sampling parameters
samp_param <- read_csv("../data files/sampled_factors_output_ensemble_sd_20260821.csv")
## mapping file
feature_map <-read_csv("feature_mapping.csv")


## Retrieve queries for all scenarios in the dataset,
## formatted as a single table
bio_prod <- getQuery(test, "biofuel production by sector") %>%
  left_join(samp_param, by = c("scenario"))

ethanol_prod <- getQuery(test, "ethanol production by technology") %>%
  left_join(samp_param, by = c("scenario"))

ref_liq_price <- getQuery(test, "refined liquids enduse prices by technology") %>%
  left_join(samp_param, by = c("scenario"))

gasoline_price <- getQuery(test, "refined liquids gasoline pool prices by technology") %>%
  left_join(samp_param, by = c("scenario"))

ref_liq_consump <- getQuery(test, "total refined liquids consumption by technology") %>%
  left_join(samp_param, by = c("scenario"))

ref_liq_prod <- getQuery(test, "refined liquids production by tech") %>%
  left_join(samp_param, by = c("scenario"))

ref_liq_prod_cost <- getQuery(test, "refined liquids production costs by tech") %>%
  left_join(samp_param, by = c("scenario"))

biofuel_prices <- getQuery(test, "biofuel prices") %>%
  left_join(samp_param, by = c("scenario"))

outputs <- getQuery(test, "outputs by tech") %>%
  left_join(samp_param, by = c("scenario"))


# ============================================================================
# ============================================================================
#### SUPPLY Side One SSP Ensemble ####
## Load an existing project
supply_prj <- loadProject('../data files/ensemble_sonly_20260821.dat')
## Load sampling parameters
samp_param <- read_csv("../data files/sampled_factors_output_ensemble_sonly_20260821.csv")

feature_map_supply_prod <-read_csv("feature_mapping_supply_prod.csv")
feature_map_supply_cons <-read_csv("feature_mapping_supply_cons.csv")


## Retrieve queries for all scenarios in the dataset,
## formatted as a single table
bio_prod_cont <- getQuery(supply_prj, "biofuel production by sector") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

ethanol_prod_cont <- getQuery(supply_prj, "ethanol production by technology") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

ref_liq_price_cont <- getQuery(supply_prj, "refined liquids enduse prices by technology") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

gasoline_price_cont <- getQuery(supply_prj, "refined liquids gasoline pool prices by technology") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

ref_liq_consump_cont <- getQuery(supply_prj, "total refined liquids consumption by technology") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

ref_liq_prod_cont <- getQuery(supply_prj, "refined liquids production by tech") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

ref_liq_prod_cost_cont <- getQuery(supply_prj, "refined liquids production costs by tech") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

biofuel_prices_cont <- getQuery(supply_prj, "biofuel prices") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))

outputs_cont <- getQuery(supply_prj, "outputs by tech") %>%
  left_join(samp_param, by = c("scenario")) %>%
  select(-c("pop_gdp", "eth_blendwall", "gas_demand"))




# ============================================================================

# ============================================================================
#### Figure 2 part 1: Biofuel consumption over time ####

# Supply and Demand
prod_soybean <- outputs %>%
  filter(region == "USA",
         Units == "EJ",
         output == "soybean renewable diesel jet fuel" | output == "soybean renewable diesel joint") %>%
  mutate(output = gsub("soybean renewable diesel joint", "soybean renewable diesel", output)) %>%
  mutate(year = as.numeric(year)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  select(-sector, -subsector, -technology) %>%
  rename(technology = output)

ref_liquid_cons_tech <- ref_liq_consump %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  mutate(year = as.numeric(year)) %>%
  filter(region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
           technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT" |
           technology == "soybean biodiesel refining" | technology == "oilcrop biodiesel refining" | technology == "oilpalm biodiesel refining" |
           technology == "other biodiesel" | technology == "rapeseed biodiesel refining" | technology == "cellulosic ethanol refining" |
           technology == "sugar cane ethanol refining" | technology == "oilcrop renewable diesel" | technology == "oilpalm renewable diesel" |
           technology == "rapeseed renewable diesel") %>%
  select(-sector, -subsector, -output, -delete) %>%
  bind_rows(prod_soybean) %>%
  mutate(technology = gsub("corn ETJ", "Corn Ethanol Jet Biofuel", technology),
         technology = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", technology),
         technology = gsub("oilcrop renewable diesel", "Oilcrop Biodiesel", technology),
         technology = gsub("oilpalm renewable diesel", "Oilpalm Biodiesel", technology),
         technology = gsub("rapeseed renewable diesel", "Rapeseed Biodiesel", technology),
         technology = gsub("oilcrop biodiesel refining", "Oilcrop Biodiesel", technology),
         technology = gsub("oilpalm biodiesel refining", "Oilpalm Biodiesel", technology),
         technology = gsub("other biodiesel", "Other Biodiesel", technology),
         technology = gsub("rapeseed biodiesel refining", "Rapeseed Biodiesel", technology),
         technology = gsub("soybean biodiesel refining", "Soybean Biodiesel", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("cellulosic ethanol refining", "Cellulosic Ethanol", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("sugar cane ethanol refining", "Sugar Cane Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", technology),
         technology = gsub("soybean renewable diesel", "Soybean Biodiesel", technology)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  group_by(technology, year) %>%
  mutate(value = mean(value)) %>%
  distinct(technology, year, value)

ref_liquid_cons_tech %>%
  ggplot() +
  geom_bar(data=ref_liquid_cons_tech, aes(x=year, y=value, fill=technology), stat="identity") +
  scale_fill_manual(values = biofuel_tech_all_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Mean USA Biofuel Consumption" ) +
  xlab("") +
  ylab("EJ") +
  theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20)) -> fig1_a_sd

ggsave("Biofuel Consumption in the USA demand.png", dpi=600/2, width=4000/300, height=2000/300)


## Biofuel consumption (our techs)
prod_soybean <- outputs %>%
  filter(region == "USA",
         Units == "EJ",
         output == "soybean renewable diesel jet fuel" | output == "soybean renewable diesel joint") %>%
  mutate(output = gsub("soybean renewable diesel joint", "soybean renewable diesel", output)) %>%
  mutate(year = as.numeric(year)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  select(-sector, -subsector, -technology) %>%
  rename(technology = output)

ref_liquid_cons_tech <- ref_liq_consump %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  mutate(year = as.numeric(year)) %>%
  filter(region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
           technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT") %>%
  select(-sector, -subsector, -output, -delete) %>%
  bind_rows(prod_soybean) %>%
  mutate(technology = gsub("corn ETJ", "Corn Ethanol Jet Biofuel", technology),
         technology = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", technology),
         technology = gsub("soybean renewable diesel", "Soybean Biodiesel", technology)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  group_by(technology, year) %>%
  mutate(value = mean(value)) %>%
  distinct(technology, year, value)

ref_liquid_cons_tech %>%
  ggplot() +
  geom_bar(data=ref_liquid_cons_tech, aes(x=year, y=value, fill=technology), stat="identity") +
  scale_fill_manual(values = biofuel_tech_all_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Mean USA Biofuel Consumption (SD Ensemble)" ) +
  xlab("") +
  ylab("EJ") +
  theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20))

ggsave("Biofuel Consumption in the USA (our techs) demand.png", dpi=600/2, width=4600/300, height=2000/300)


# Supply Only
prod_soybean <- outputs_cont %>%
  filter(region == "USA",
         Units == "EJ",
         output == "soybean renewable diesel jet fuel" | output == "soybean renewable diesel joint") %>%
  mutate(output = gsub("soybean renewable diesel joint", "soybean renewable diesel", output)) %>%
  mutate(year = as.numeric(year)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  select(-sector, -subsector, -technology) %>%
  rename(technology = output)

ref_liquid_cons_tech <- ref_liq_consump_cont %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  mutate(year = as.numeric(year)) %>%
  filter(region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
           technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT" |
           technology == "soybean biodiesel refining" | technology == "oilcrop biodiesel refining" | technology == "oilpalm biodiesel refining" |
           technology == "other biodiesel" | technology == "rapeseed biodiesel refining" | technology == "cellulosic ethanol refining" |
           technology == "sugar cane ethanol refining" | technology == "oilcrop renewable diesel" | technology == "oilpalm renewable diesel" |
           technology == "rapeseed renewable diesel") %>%
  select(-sector, -subsector, -output, -delete) %>%
  bind_rows(prod_soybean) %>%
  mutate(technology = gsub("corn ETJ", "Corn Ethanol Jet Biofuel", technology),
         technology = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", technology),
         technology = gsub("oilcrop renewable diesel", "Oilcrop Biodiesel", technology),
         technology = gsub("oilpalm renewable diesel", "Oilpalm Biodiesel", technology),
         technology = gsub("rapeseed renewable diesel", "Rapeseed Biodiesel", technology),
         technology = gsub("oilcrop biodiesel refining", "Oilcrop Biodiesel", technology),
         technology = gsub("oilpalm biodiesel refining", "Oilpalm Biodiesel", technology),
         technology = gsub("other biodiesel", "Other Biodiesel", technology),
         technology = gsub("rapeseed biodiesel refining", "Rapeseed Biodiesel", technology),
         technology = gsub("soybean biodiesel refining", "Soybean Biodiesel", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("cellulosic ethanol refining", "Cellulosic Ethanol", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("sugar cane ethanol refining", "Sugar Cane Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", technology),
         technology = gsub("soybean renewable diesel", "Soybean Biodiesel", technology)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  group_by(technology, year) %>%
  mutate(value = mean(value)) %>%
  distinct(technology, year, value)

ref_liquid_cons_tech %>%
  ggplot() +
  geom_bar(data=ref_liquid_cons_tech, aes(x=year, y=value, fill=technology), stat="identity") +
  scale_fill_manual(values = biofuel_tech_all_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Mean USA Biofuel Consumption" ) +
  xlab("") +
  ylab("EJ") +
  theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20)) -> fig1_a_s

ggsave("Biofuel Consumption in the USA supply.png", dpi=600/2, width=4000/300, height=2000/300)


## Biofuel consumption (our techs)
prod_soybean <- outputs_cont %>%
  filter(region == "USA",
         Units == "EJ",
         output == "soybean renewable diesel jet fuel" | output == "soybean renewable diesel joint") %>%
  mutate(output = gsub("soybean renewable diesel joint", "soybean renewable diesel", output)) %>%
  mutate(year = as.numeric(year)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  select(-sector, -subsector, -technology) %>%
  rename(technology = output)

ref_liquid_cons_tech <- ref_liq_consump_cont %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  mutate(year = as.numeric(year)) %>%
  filter(region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
           technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT") %>%
  select(-sector, -subsector, -output, -delete) %>%
  bind_rows(prod_soybean) %>%
  mutate(technology = gsub("corn ETJ", "Corn Ethanol Jet Biofuel", technology),
         technology = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch Renewable Diesel", technology),
         technology = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", technology),
         technology = gsub("soybean renewable diesel", "Soybean Biodiesel", technology)) %>%
  filter(year > 2021, year < 2080) %>%
  distinct() %>%
  group_by(technology, year) %>%
  mutate(value = mean(value)) %>%
  distinct(technology, year, value)

ref_liquid_cons_tech %>%
  ggplot() +
  geom_bar(data=ref_liquid_cons_tech, aes(x=year, y=value, fill=technology), stat="identity") +
  scale_fill_manual(values = biofuel_tech_all_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Mean USA Biofuel Consumption (S-only Ensemble)" ) +
  xlab("") +
  ylab("EJ") +
  theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20))

ggsave("Biofuel Consumption in the USA (our techs) supply.png", dpi=600/2, width=4600/300, height=2000/300)
# ============================================================================
# ============================================================================
#### Figure 2 part 2: Coefficient of Variation ####

# Supply and Demand
df_filt <- ref_liq_consump %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  filter(region == "USA",
         Units == "EJ",
         year > 2021, year < 2080,
         technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
         | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
  mutate(technology = gsub("FT biojet", "Fischer-Tropsch", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch", technology),
         technology = gsub("corn ETJ", "Corn Ethanol", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("soybean renewable diesel", "Soybean HEFA", technology)) %>%
  group_by(technology, year) %>%
  mutate(cv = sd(value)/mean(value),
         year = as.numeric(year)) %>%
  select(technology, year, cv) %>%
  distinct()


df_filt %>%
  ggplot() +
  geom_col(aes(x=year, y=cv, fill = technology), position = "dodge") +
  scale_fill_manual(values = agg_fill_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Variability in USA Biofuel Consumption" ) +
  xlab("") +
  ylab("Coefficient of Variation") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20),
        legend.position = c(0.98, 0.98),
        legend.justification = c("right", "top")) -> fig1_b_sd


ggsave("Biofuel Consumption in the USA CV demand.png", dpi=600/2, width=4600/300, height=2000/300)

# Supply
df_filt <- ref_liq_consump_cont %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  filter(region == "USA",
         Units == "EJ",
         year > 2021, year < 2080,
         technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
         | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
  mutate(technology = gsub("FT biojet", "Fischer-Tropsch", technology),
         technology = gsub("renewable diesel FT", "Fischer-Tropsch", technology),
         technology = gsub("FT biofuel RD", "Fischer-Tropsch", technology),
         technology = gsub("corn ETJ", "Corn Ethanol", technology),
         technology = gsub("corn ethanol refining", "Corn Ethanol", technology),
         technology = gsub("corn ethanol renewable diesel", "Corn Ethanol", technology),
         technology = gsub("soybean renewable diesel", "Soybean HEFA", technology)) %>%
  group_by(technology, year) %>%
  mutate(cv = sd(value)/mean(value),
         year = as.numeric(year)) %>%
  select(technology, year, cv) %>%
  distinct()


df_filt %>%
  ggplot() +
  geom_col(aes(x=year, y=cv, fill = technology), position = "dodge") +
  scale_fill_manual(values = agg_fill_color) +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Variability in USA Biofuel Consumption" ) +
  xlab("") +
  ylab("Coefficient of Variation") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20),
        legend.position = c(0.98, 0.98),
        legend.justification = c("right", "top")) -> fig1_b_s


ggsave("Biofuel Consumption in the USA CV supply.png", dpi=600/2, width=4600/300, height=2000/300)



### combining for paper ###
# supply and demand
(fig1_a_sd / fig1_b_sd) +
  plot_annotation(
    title = "SD Ensemble",
    tag_levels = "a",
    theme = theme(
      plot.title = element_text(
        size = 28,      # Increase as desired (e.g., 30 or 32)
        face = "bold",
        hjust = 0.5
      ),
      plot.tag = element_text(
        size = 20,
        face = "bold"
      )
    )
  )

ggsave("fig1_sd.png", dpi=600/2, width=4000/300, height=4000/300)

# supply
(fig1_a_s / fig1_b_s) +
  plot_annotation(
    title = "S-only Ensemble",
    tag_levels = "a",
    theme = theme(
      plot.title = element_text(
        size = 28,      # Increase as desired (e.g., 30 or 32)
        face = "bold",
        hjust = 0.5
      ),
      plot.tag = element_text(
        size = 20,
        face = "bold"
      )
    )
  )

ggsave("fig1_s.png", dpi=600/2, width=4000/300, height=4000/300)


# ============================================================================
# ============================================================================
#### Figure 3: Feature Importance ####

# Supply and Demand
### Figure 3a: Biofuel Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Biofuel Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_a_sd

ggsave("Biofuel Consumption in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)

### Figure 3b: Corn ethanol Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Corn Ethanol Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_b_sd

ggsave("Corn Ethanol Consumption in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)


### Figure 3c: Soybean HEFA Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "soybean renewable diesel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Soybean HEFA Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_c_sd

ggsave("Soybean HEFA Consumption in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)


### Figure 3d: FT Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
          technology == "FT biojet"| technology == "FT biofuel RD"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Fischer-Tropsch Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_d_sd

ggsave("FT Consumption in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)



# Supply
### Figure 3a: Biofuel Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()


  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Biofuel Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_a_s

ggsave("Biofuel Consumption in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)

### Figure 3b: Corn ethanol Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()


  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Corn Ethanol Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_b_s

ggsave("Corn Ethanol Consumption in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)


### Figure 3c: Soybean HEFA Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "soybean renewable diesel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()


  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Soybean HEFA Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_c_s

ggsave("Soybean HEFA Consumption in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)


### Figure 3d: FT Consumption
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == y,
           region == "USA",
           Units == "EJ",
           technology == "FT biojet"| technology == "FT biofuel RD"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_biofuel_consumption <- do.call(rbind, result_list)

# Normalize within year
feature_importance_biofuel_consumption_normalized <- feature_importance_biofuel_consumption %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_biofuel_consumption_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Fischer-Tropsch Consumption in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) -> fig2_d_s

ggsave("FT Consumption in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)



###combining for paper###
#supply and demand
((fig2_a_sd + fig2_b_sd) /
    (fig2_d_sd + fig2_c_sd)) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "SD Ensemble",
    tag_levels = "a"
  ) &
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold", size = 16),
    plot.title = element_text(
      face = "bold",
      size = 22,
      hjust = 0.5
    )
  )

ggsave("fig2_sd.png", dpi=600/2, width=4200/300, height=3400/300)

#supply
((fig2_a_s + fig2_b_s) /
    (fig2_d_s + fig2_c_s)) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "S-only Ensemble",
    tag_levels = "a"
  ) &
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold", size = 16),
    plot.title = element_text(
      face = "bold",
      size = 22,
      hjust = 0.5
    )
  )

ggsave("fig2_s.png", dpi=600/2, width=4200/300, height=3400/300)


# ============================================================================
# ============================================================================
#### Figure 4: Feature Importance Aviation vs Non-Aviation (2075) ####

# Supply and Demand
### Figure 4a: Biofuel Consumption
df_filt <- ref_liq_consump %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  filter(year == 2075,
         region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
         | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
  mutate(technology = gsub("FT biofuel RD", "Non-Jet", technology),
         technology = gsub("renewable diesel FT", "Non-Jet", technology),
         technology = gsub("FT biojet", "Jet", technology),
         technology = gsub("corn ETJ", "Jet", technology),
         technology = gsub("corn ethanol renewable diesel", "Non-Jet", technology),
         technology = gsub("corn ethanol refining", "Non-Jet", technology)) %>%
  mutate(technology = case_when(
    technology == "soybean renewable diesel" &
      output == "aviation fuels" ~ "Jet",
    technology == "soybean renewable diesel" &
      output == "refined liquids enduse" ~ "Non-Jet",
    TRUE ~ technology)) %>%
  group_by(scenario, technology) %>%
  mutate(value = sum(value)) %>%
  select(-c("sector", "subsector", "output")) %>%
  distinct()


### Jet first ###
#filter data to just what we need to run CART - factors that are varied and value of interest
#regression - mean values
df_filt_jet <- df_filt %>%
  filter(technology == "Jet")

# Convert to factors
df_filt_jet$pop_gdp <- as.factor(df_filt_jet$pop_gdp)
df_filt_jet$eth_blendwall <- as.factor(df_filt_jet$eth_blendwall)
df_filt_jet$gas_demand <- as.factor(df_filt_jet$gas_demand)

# Regression dataset
df_regr <- subset(df_filt_jet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "pop_gdp",
  "eth_blendwall", "gas_demand", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Jet" = "percent_importance")

### Non-jet ###
#filter data to just what we need to run CART - factors that are varied and value of interest
#regression - mean values
df_filt_nonjet <- df_filt %>%
  filter(technology == "Non-Jet")

# Convert to factors
df_filt_nonjet$pop_gdp <- as.factor(df_filt_nonjet$pop_gdp)
df_filt_nonjet$eth_blendwall <- as.factor(df_filt_nonjet$eth_blendwall)
df_filt_nonjet$gas_demand <- as.factor(df_filt_nonjet$gas_demand)

# Regression dataset
df_regr <- subset(df_filt_nonjet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "pop_gdp",
  "eth_blendwall", "gas_demand", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance_combined_consumption <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Non-Jet" = "percent_importance") %>%
  full_join(normal_importance, by = "feature") %>%
  gather(key = "param",value = "importance",`Non-Jet`, Jet) %>%
  mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
  mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
  feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
  feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
  feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
  feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
  feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
  feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
  feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
  feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
  feature = gsub("FT_cost", "FT non-energy cost", feature),
  feature = gsub("FT_coef", "FT coefficient", feature),
  feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
  feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
  feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
  feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
  feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
  feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
  feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
  feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
  feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
  feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
  feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
  feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
  feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
  feature = gsub("LN3_crops", "Logit exponent for crops", feature),
  feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature),
  feature = gsub("pop_gdp", "Population and economic growth", feature),
  feature = gsub("eth_blendwall", "Corn ethanol blendwall constraint", feature),
  feature = gsub("gas_demand", "Share weights for electric light-duty vehicles", feature))

normal_importance_combined_consumption %>%
  ggplot(aes(x = param, y = importance, fill = feature)) +
  geom_col() +
  scale_fill_manual(values = param_color_all) +
  labs(x = "",
       y = "",
       title = "SD Ensemble") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) +
  guides(fill = guide_legend(ncol = 1)) -> fig3_a

ggsave("Jet vs Non-Jet Feature Importance demand.png", dpi=600/2, width=4400/300, height=3000/300)


# Supply
### Figure 4a: Biofuel Consumption
df_filt <- ref_liq_consump_cont %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  filter(year == 2075,
         region == "USA",
         Units == "EJ",
         technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
         | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
  mutate(technology = gsub("FT biofuel RD", "Non-Jet", technology),
         technology = gsub("renewable diesel FT", "Non-Jet", technology),
         technology = gsub("FT biojet", "Jet", technology),
         technology = gsub("corn ETJ", "Jet", technology),
         technology = gsub("corn ethanol renewable diesel", "Non-Jet", technology),
         technology = gsub("corn ethanol refining", "Non-Jet", technology)) %>%
  mutate(technology = case_when(
    technology == "soybean renewable diesel" &
      output == "aviation fuels" ~ "Jet",
    technology == "soybean renewable diesel" &
      output == "refined liquids enduse" ~ "Non-Jet",
    TRUE ~ technology)) %>%
  group_by(scenario, technology) %>%
  mutate(value = sum(value)) %>%
  select(-c("sector", "subsector", "output")) %>%
  distinct()


### Jet first ###
#filter data to just what we need to run CART - factors that are varied and value of interest
#regression - mean values
df_filt_jet <- df_filt %>%
  filter(technology == "Jet")

# Regression dataset
df_regr <- subset(df_filt_jet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Jet" = "percent_importance")

### Non-jet ###
#filter data to just what we need to run CART - factors that are varied and value of interest
#regression - mean values
df_filt_nonjet <- df_filt %>%
  filter(technology == "Non-Jet")


# Regression dataset
df_regr <- subset(df_filt_nonjet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance_combined_consumption <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Non-Jet" = "percent_importance") %>%
  full_join(normal_importance, by = "feature") %>%
  gather(key = "param",value = "importance",`Non-Jet`, Jet) %>%
  mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
  mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
         feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
         feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
         feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
         feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
         feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
         feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
         feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
         feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
         feature = gsub("FT_cost", "FT non-energy cost", feature),
         feature = gsub("FT_coef", "FT coefficient", feature),
         feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
         feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
         feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
         feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
         feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
         feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
         feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
         feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
         feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
         feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
         feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
         feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
         feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
         feature = gsub("LN3_crops", "Logit exponent for crops", feature),
         feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature))

normal_importance_combined_consumption %>%
  ggplot(aes(x = param, y = importance, fill = feature)) +
  geom_col() +
  scale_fill_manual(values = param_color) +
  labs(x = "",
       y = "% Feature Importance",
       title = "S-only Ensemble") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.position = "none") -> fig3_b

ggsave("Jet vs Non-Jet Feature Importance supplqy.png", dpi=600/2, width=4400/300, height=1600/300)


###combine for paper###
fig3_b + fig3_a

ggsave("fig3.png", dpi=600/2, width=3800/300, height=2500/300)

# ============================================================================
# ============================================================================
#### Figure 5: Feature Importance Aviation vs Non-Aviation Fuel Cost (deprecated) ####

# Supply and Demand
### Figure 5a: Aviation Cost
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- biofuel_prices %>%
    filter(year == y,
           region == "USA",
           fuel == "corn ETJ jet fuel" | fuel == "FT biojet"| fuel == "soybean renewable diesel jet fuel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_fuel_price <- do.call(rbind, result_list)

# Normalize within year
feature_importance_fuel_price_normalized <- feature_importance_fuel_price %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_fuel_price_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Aviation Biofuel Price in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14))

ggsave("Aviation Fuel Price in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)

### Figure 5b: Non-Aviation Cost
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- biofuel_prices %>%
    filter(year == y,
           region == "USA",
           fuel == "FT biofuel RD"| fuel == "FT biofuel"| fuel == "corn ethanol"| fuel == "corn ethanol renewable diesel"|
           fuel == "soybean renewable diesel" | fuel == "soybean renewable diesel joint") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_fuel_price <- do.call(rbind, result_list)

# Normalize within year
feature_importance_fuel_price_normalized <- feature_importance_fuel_price %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_fuel_price_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Non-Aviation Biofuel Price in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14))

ggsave("Non-Aviation Fuel Price in the USA FI demand.png", dpi=600/2, width=3000/300, height=2000/300)



# Supply
### Figure 5a: Aviation Cost
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- biofuel_prices_cont %>%
    filter(year == y,
           region == "USA",
           fuel == "corn ETJ jet fuel" | fuel == "FT biojet"| fuel == "soybean renewable diesel jet fuel") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    distinct()

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_fuel_price <- do.call(rbind, result_list)

# Normalize within year
feature_importance_fuel_price_normalized <- feature_importance_fuel_price %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_fuel_price_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Aviation Biofuel Price in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14))

ggsave("Aviation Fuel Price in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)

### Figure 5b: Non-Aviation Cost
years <- c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075")

result_list <- list()

for (y in years) {

  # Filter + preprocess
  df_filt <- biofuel_prices_cont %>%
    filter(year == y,
           region == "USA",
           fuel == "FT biofuel RD"| fuel == "FT biofuel"| fuel == "corn ethanol"| fuel == "corn ethanol renewable diesel"|
             fuel == "soybean renewable diesel" | fuel == "soybean renewable diesel joint") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    distinct()


  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "value"
  ))

  # Fit CART
  fit_regr <- rpart(
    value ~ ., method = "anova", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  imp <- fit_regr$variable.importance

  if (is.null(imp)) next

  df_imp <- data.frame(
    feature = names(imp),
    importance = as.numeric(imp),
    year = y
  )

  # Store
  result_list[[y]] <- df_imp
}

# Combine all years
feature_importance_fuel_price <- do.call(rbind, result_list)

# Normalize within year
feature_importance_fuel_price_normalized <- feature_importance_fuel_price %>%
  mutate(year = as.integer(year)) %>%
  group_by(feature) %>%
  complete(year = 2025:2075) %>%
  arrange(year) %>%
  mutate(
    first_year = min(year[!is.na(importance)]),
    importance = if (sum(!is.na(importance)) == 1) {
      # if only one observed value:
      ifelse(
        year < first_year,
        0,
        importance[!is.na(importance)]
      )
    } else {
      # interpolate + forward extrapolate only
      vals <- approx(
        x = year[!is.na(importance)],
        y = importance[!is.na(importance)],
        xout = year,
        rule = 2
      )$y
      # set years before first observation to 0
      vals[year < first_year] <- 0
      vals
    }) %>%
  select(-first_year) %>%
  ungroup() %>%
  left_join(feature_map) %>%
  group_by(year,agg) %>%
  mutate(importance=sum(importance)) %>%
  distinct(importance,year,agg) %>%
  group_by(year) %>%
  mutate(percent_importance = importance / sum(importance) * 100)


ggplot(feature_importance_fuel_price_normalized, aes(x = year, y = percent_importance, fill = agg)) +
  scale_fill_manual(values = agg_fill_color) +
  geom_area(position = "stack") +
  theme(panel.spacing = unit(3, "lines")) +
  scale_x_continuous(breaks = seq(2025, 2075, 5)) +
  ggtitle( "Non-Aviation Biofuel Price in the USA" ) +
  ylab("% Feature Importance") +
  xlab("") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14))

ggsave("Non-Aviation Fuel Price in the USA FI supply.png", dpi=600/2, width=3000/300, height=2000/300)

# ============================================================================
# ============================================================================
#### Figure 5: Feature Importance Aviation vs Non-Aviation Fuel Cost (2075) ####

# Supply and Demand
### Figure 5s: Biofuel Price (Jet)
df_filt_jet <- biofuel_prices %>%
  filter(year == 2075,
         region == "USA",
         fuel == "corn ETJ jet fuel" | fuel == "FT biojet"| fuel == "soybean renewable diesel jet fuel") %>%
  group_by(scenario) %>%
  mutate(value = sum(value)) %>%
  distinct()


### Jet first ###
# Convert to factors
df_filt_jet$pop_gdp <- as.factor(df_filt_jet$pop_gdp)
df_filt_jet$eth_blendwall <- as.factor(df_filt_jet$eth_blendwall)
df_filt_jet$gas_demand <- as.factor(df_filt_jet$gas_demand)

# Regression dataset
df_regr <- subset(df_filt_jet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "pop_gdp",
  "eth_blendwall", "gas_demand", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Jet" = "percent_importance")

### Non-jet ###
#filter data to just what we need to run CART - factors that are varied and value of interest
#regression - mean values
# Filter + preprocess
df_filt_nonjet <- biofuel_prices %>%
  filter(year == 2075,
         region == "USA",
         fuel == "FT biofuel RD"| fuel == "FT biofuel"| fuel == "corn ethanol"| fuel == "corn ethanol renewable diesel"|
           fuel == "soybean renewable diesel" | fuel == "soybean renewable diesel joint") %>%
  group_by(scenario) %>%
  mutate(value = sum(value)) %>%
  distinct()

# Convert to factors
df_filt_nonjet$pop_gdp <- as.factor(df_filt_nonjet$pop_gdp)
df_filt_nonjet$eth_blendwall <- as.factor(df_filt_nonjet$eth_blendwall)
df_filt_nonjet$gas_demand <- as.factor(df_filt_nonjet$gas_demand)

# Regression dataset
df_regr <- subset(df_filt_nonjet, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "pop_gdp",
  "eth_blendwall", "gas_demand", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance_combined_consumption <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Non-Jet" = "percent_importance") %>%
  full_join(normal_importance, by = "feature") %>%
  gather(key = "param",value = "importance",`Non-Jet`, Jet) %>%
  mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
  mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
         feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
         feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
         feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
         feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
         feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
         feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
         feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
         feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
         feature = gsub("FT_cost", "FT non-energy cost", feature),
         feature = gsub("FT_coef", "FT coefficient", feature),
         feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
         feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
         feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
         feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
         feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
         feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
         feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
         feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
         feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
         feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
         feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
         feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
         feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
         feature = gsub("LN3_crops", "Logit exponent for crops", feature),
         feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature),
         feature = gsub("pop_gdp", "Population and economic growth", feature),
         feature = gsub("eth_blendwall", "Corn ethanol blendwall constraint", feature),
         feature = gsub("gas_demand", "Share weights for electric light-duty vehicles", feature))

normal_importance_combined_consumption %>%
  ggplot(aes(x = param, y = importance, fill = feature)) +
  geom_col() +
  scale_fill_manual(values = param_color_all) +
  labs(x = "",
       y = "",
       title = "SD Ensemble") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.title = element_blank(),
        legend.text = element_text(size = 14)) +
  guides(fill = guide_legend(ncol = 1)) -> fig3_as

ggsave("Jet vs Non-Jet Cost Feature Importance demand.png", dpi=600/2, width=4400/300, height=3000/300)


# Supply
### Figure 5s: Biofuel Prices
### Jet first ###
# Filter + preprocess
df_filt <- biofuel_prices_cont %>%
  filter(year == 2075,
         region == "USA",
         fuel == "corn ETJ jet fuel" | fuel == "FT biojet"| fuel == "soybean renewable diesel jet fuel") %>%
  group_by(scenario) %>%
  mutate(value = sum(value)) %>%
  distinct()

# Regression dataset
df_regr <- subset(df_filt, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Jet" = "percent_importance")

### Non-jet ###
# Filter + preprocess
df_filt <- biofuel_prices_cont %>%
  filter(year == 2075,
         region == "USA",
         fuel == "FT biofuel RD"| fuel == "FT biofuel"| fuel == "corn ethanol"| fuel == "corn ethanol renewable diesel"|
           fuel == "soybean renewable diesel" | fuel == "soybean renewable diesel joint") %>%
  group_by(scenario) %>%
  mutate(value = sum(value)) %>%
  distinct()


# Regression dataset
df_regr <- subset(df_filt, select = c(
  "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
  "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
  "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
  "LN3_man_unman_forest",
  "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
  "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
  "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
  "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
  "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
  "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
  "soybean_rd_low_h2_coef", "value"
))

#fit regression tree
fit_regr <- rpart(value ~ .,method="anova",data=df_regr,
                  minsplit=50,
                  cp=-1,
                  #maxdepth =2
) #minsplit = minimum # observations in a node to attempt a split

#plot
rpart.plot(fit_regr)

#get feature importance
regr_importances <- fit_regr$variable.importance

#normalize importance
df_imp <- data.frame(
  feature = names(regr_importances),
  importance = as.numeric(regr_importances))

normal_importance_combined_consumption <- df_imp %>%
  mutate(percent_importance = importance / sum(importance) * 100) %>%
  select(-importance) %>%
  rename("Non-Jet" = "percent_importance") %>%
  full_join(normal_importance, by = "feature") %>%
  gather(key = "param",value = "importance",`Non-Jet`, Jet) %>%
  mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
  mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
         feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
         feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
         feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
         feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
         feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
         feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
         feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
         feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
         feature = gsub("FT_cost", "FT non-energy cost", feature),
         feature = gsub("FT_coef", "FT coefficient", feature),
         feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
         feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
         feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
         feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
         feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
         feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
         feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
         feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
         feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
         feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
         feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
         feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
         feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
         feature = gsub("LN3_crops", "Logit exponent for crops", feature),
         feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature))

normal_importance_combined_consumption %>%
  ggplot(aes(x = param, y = importance, fill = feature)) +
  geom_col() +
  scale_fill_manual(values = param_color) +
  labs(x = "",
       y = "% Feature Importance",
       title = "S-only Ensemble") +
  theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=20, hjust = 0.5),
        axis.title.x = element_text(size=14),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=14),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=14),
        legend.position = "none") -> fig3_bs

ggsave("Jet vs Non-Jet Cost Feature Importance supply.png", dpi=600/2, width=4400/300, height=1600/300)


###combine for paper###
fig3_bs + fig3_as

ggsave("fig3s.png", dpi=600/2, width=3800/300, height=2500/300)

# ============================================================================
# ============================================================================
#### Figure 6: Extremes: Biofuel consumption over time ####

# Supply and Demand
### Figure 6a: Distribution
ref_liquid_cons_tech <- ref_liq_consump %>%
  separate(`physical-output`, c("delete", "year"), "=") %>%
  mutate(year = as.numeric(year)) %>%
  filter(region == "USA",
         Units == "EJ",
         year == 2075,
         technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
           technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT" | technology == "soybean renewable diesel" |
           technology == "soybean biodiesel refining" | technology == "oilcrop biodiesel refining" | technology == "oilpalm biodiesel refining" |
           technology == "other biodiesel" | technology == "rapeseed biodiesel refining" | technology == "cellulosic ethanol refining" |
           technology == "sugar cane ethanol refining" | technology == "oilcrop renewable diesel" | technology == "oilpalm renewable diesel" |
           technology == "rapeseed renewable diesel") %>%
  select(-sector, -subsector, -output, -delete) %>%
  distinct() %>%
  group_by(scenario) %>%
  mutate(value = sum(value)) %>%
  distinct(scenario, value)


### Highest 5% ###
highest_5pct_values <- ref_liquid_cons_tech %>%
  ungroup() %>%
  filter(value >= quantile(value, 0.95, na.rm = TRUE)) %>%
  select(value)
### Lowest 5% ###
lowest_5pct_values <- ref_liquid_cons_tech %>%
  ungroup() %>%
  filter(value <= quantile(value, 0.05, na.rm = TRUE)) %>%
  select(value)


ggplot(ref_liquid_cons_tech, aes(x = value)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 30,
                 fill = "#8FCBB2",
                 color = "black") +
  stat_function(
    fun = dnorm,
    args = list(
      mean = mean(ref_liquid_cons_tech$value, na.rm = TRUE),
      sd = sd(ref_liquid_cons_tech$value, na.rm = TRUE)
    ),
    color = "#381A1B",
    linewidth = 1
  ) +
  xlab("Biofuel Consumption (EJ)") +
  ylab("Density") +
  theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
  theme(panel.background = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line( size=.1, color="gray"),
        panel.grid.major.y = element_line( size=.1, color="gray"),
        plot.title = element_text(face="bold", size=30, hjust = 0.5),
        axis.title.x = element_text(size=20),
        axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
        axis.title.y = element_text(size=20),
        axis.text.y  = element_text(size=14),
        strip.text = element_text(size=20),
        legend.title = element_blank(),
        legend.text = element_text(size = 20)) +
  annotate(
          "rect",
          xmin = min(lowest_5pct_values$value),
          xmax = max(lowest_5pct_values$value),
          ymin = -Inf,
          ymax = Inf,
          alpha = 0.3,
          fill = "#6E65C3"
        ) +
  annotate(
    "rect",
    xmin = min(highest_5pct_values$value),
    xmax = max(highest_5pct_values$value),
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.3,
    fill = "#C96F1A"
  )

ggsave("Biofuel Consumption in the USA distribution demand.png", dpi=600/2, width=3000/300, height=2000/300)


### Figure 6b: Feature Importance of Highest and Lowest 5%
### Highest 5% ###
highest_5pct_scenarios <- ref_liquid_cons_tech %>%
  ungroup() %>%
  filter(value >= quantile(value, 0.95, na.rm = TRUE)) %>%
  select(scenario)

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    mutate(class = if_else(scenario %in% highest_5pct_scenarios$scenario, "high_extreme","not_extreme")) %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == 2075,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)
  df_filt$class <- as.factor(df_filt$class)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "class"
  ))

  # Fit CART
  fit_regr <- rpart(
    class ~ ., method = "class", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  regr_importances <- fit_regr$variable.importance

  #normalize importance
  df_imp <- data.frame(
    feature = names(regr_importances),
    importance = as.numeric(regr_importances))

  normal_importance <- df_imp %>%
    mutate(percent_importance = importance / sum(importance) * 100) %>%
    select(-importance) %>%
    rename("High Extreme" = "percent_importance")


  ### Lowest 5% ###
  lowest_5pct_scenarios <- ref_liquid_cons_tech %>%
    ungroup() %>%
    filter(value <= quantile(value, 0.05, na.rm = TRUE)) %>%
    select(scenario)

  # Filter + preprocess
  df_filt <- ref_liq_consump %>%
    mutate(class = if_else(scenario %in% lowest_5pct_scenarios$scenario, "low_extreme","not_extreme")) %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == 2075,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$pop_gdp <- as.factor(df_filt$pop_gdp)
  df_filt$eth_blendwall <- as.factor(df_filt$eth_blendwall)
  df_filt$gas_demand <- as.factor(df_filt$gas_demand)
  df_filt$class <- as.factor(df_filt$class)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "pop_gdp",
    "eth_blendwall", "gas_demand", "class"
  ))

  # Fit CART
  fit_regr <- rpart(
    class ~ ., method = "class", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  regr_importances <- fit_regr$variable.importance

  #normalize importance
  df_imp <- data.frame(
    feature = names(regr_importances),
    importance = as.numeric(regr_importances))

  normal_importance_combined_consumption <- df_imp %>%
    mutate(percent_importance = importance / sum(importance) * 100) %>%
    select(-importance) %>%
    rename("Low Extreme" = "percent_importance") %>%
    full_join(normal_importance, by = "feature") %>%
    gather(key = "param",value = "importance",`Low Extreme`, 'High Extreme') %>%
    mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
    mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
           feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
           feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
           feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
           feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
           feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
           feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
           feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
           feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
           feature = gsub("FT_cost", "FT non-energy cost", feature),
           feature = gsub("FT_coef", "FT coefficient", feature),
           feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
           feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
           feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
           feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
           feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
           feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
           feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
           feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
           feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
           feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
           feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
           feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
           feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
           feature = gsub("LN3_crops", "Logit exponent for crops", feature),
           feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature),
           feature = gsub("pop_gdp", "Population and economic growth", feature),
           feature = gsub("eth_blendwall", "Corn ethanol blendwall constraint", feature),
           feature = gsub("gas_demand", "Share weights for electric light-duty vehicles", feature))


  normal_importance_combined_consumption %>%
    ggplot(aes(x = param, y = importance, fill = feature)) +
    geom_col() +
    scale_fill_manual(values = param_color_all) +
    labs(x = "",
         y = "% Feature Importance",
         title = "SD Ensemble") +
    theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
    theme(panel.background = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line( size=.1, color="gray"),
          panel.grid.major.y = element_line( size=.1, color="gray"),
          plot.title = element_text(face="bold", size=20, hjust = 0.5),
          axis.title.x = element_text(size=14),
          axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
          axis.title.y = element_text(size=14),
          axis.text.y  = element_text(size=14),
          strip.text = element_text(size=14),
          legend.title = element_blank(),
          legend.text = element_text(size = 14)) +
    guides(fill = guide_legend(ncol = 1))

  ggsave("Extreme Feature Importance demand.png", dpi=600/2, width=3000/300, height=2500/300)




  # Supply
  ### Figure 6a: Distribution
  ref_liquid_cons_tech <- ref_liq_consump_cont %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    mutate(year = as.numeric(year)) %>%
    filter(region == "USA",
           Units == "EJ",
           year == 2075,
           technology == "corn ETJ" | technology == "corn ethanol refining" | technology == "corn ethanol renewable diesel" |
             technology == "FT biojet" | technology == "FT biofuel RD" | technology == "renewable diesel FT" | technology == "soybean renewable diesel" |
             technology == "soybean biodiesel refining" | technology == "oilcrop biodiesel refining" | technology == "oilpalm biodiesel refining" |
             technology == "other biodiesel" | technology == "rapeseed biodiesel refining" | technology == "cellulosic ethanol refining" |
             technology == "sugar cane ethanol refining" | technology == "oilcrop renewable diesel" | technology == "oilpalm renewable diesel" |
             technology == "rapeseed renewable diesel") %>%
    select(-sector, -subsector, -output, -delete) %>%
    distinct() %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    distinct(scenario, value)

  ### Highest 5% ###
  highest_5pct_values <- ref_liquid_cons_tech %>%
    ungroup() %>%
    filter(value >= quantile(value, 0.95, na.rm = TRUE)) %>%
    select(value)
  ### Lowest 5% ###
  lowest_5pct_values <- ref_liquid_cons_tech %>%
    ungroup() %>%
    filter(value <= quantile(value, 0.05, na.rm = TRUE)) %>%
    select(value)


  ggplot(ref_liquid_cons_tech, aes(x = value)) +
    geom_histogram(aes(y = after_stat(density)),
                   bins = 30,
                   fill = "#8FCBB2",
                   color = "black") +
    stat_function(
      fun = dnorm,
      args = list(
        mean = mean(ref_liquid_cons_tech$value, na.rm = TRUE),
        sd = sd(ref_liquid_cons_tech$value, na.rm = TRUE)
      ),
      color = "#381A1B",
      linewidth = 1
    ) +
    xlab("Biofuel Consumption (EJ)") +
    ylab("Density") +
    theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
    theme(panel.background = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line( size=.1, color="gray"),
          panel.grid.major.y = element_line( size=.1, color="gray"),
          plot.title = element_text(face="bold", size=30, hjust = 0.5),
          axis.title.x = element_text(size=20),
          axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
          axis.title.y = element_text(size=20),
          axis.text.y  = element_text(size=14),
          strip.text = element_text(size=20),
          legend.title = element_blank(),
          legend.text = element_text(size = 20)) +
    annotate(
      "rect",
      xmin = min(lowest_5pct_values$value),
      xmax = max(lowest_5pct_values$value),
      ymin = -Inf,
      ymax = Inf,
      alpha = 0.3,
      fill = "#6E65C3"
    ) +
    annotate(
      "rect",
      xmin = min(highest_5pct_values$value),
      xmax = max(highest_5pct_values$value),
      ymin = -Inf,
      ymax = Inf,
      alpha = 0.3,
      fill = "#C96F1A"
    )

  ggsave("Biofuel Consumption in the USA distribution supply.png", dpi=600/2, width=3000/300, height=2000/300)


  ### Figure 6b: Feature Importance of Highest and Lowest 5%
  ### Highest 5% ###
  highest_5pct_scenarios <- ref_liquid_cons_tech %>%
    ungroup() %>%
    filter(value >= quantile(value, 0.95, na.rm = TRUE)) %>%
    select(scenario)

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    mutate(class = if_else(scenario %in% highest_5pct_scenarios$scenario, "high_extreme","not_extreme")) %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == 2075,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$class <- as.factor(df_filt$class)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef", "class"
  ))

  # Fit CART
  fit_regr <- rpart(
    class ~ ., method = "class", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  regr_importances <- fit_regr$variable.importance

  #normalize importance
  df_imp <- data.frame(
    feature = names(regr_importances),
    importance = as.numeric(regr_importances))

  normal_importance <- df_imp %>%
    mutate(percent_importance = importance / sum(importance) * 100) %>%
    select(-importance) %>%
    rename("High Extreme" = "percent_importance")


  ### Lowest 5% ###
  lowest_5pct_scenarios <- ref_liquid_cons_tech %>%
    ungroup() %>%
    filter(value <= quantile(value, 0.05, na.rm = TRUE)) %>%
    select(scenario)

  # Filter + preprocess
  df_filt <- ref_liq_consump_cont %>%
    mutate(class = if_else(scenario %in% lowest_5pct_scenarios$scenario, "low_extreme","not_extreme")) %>%
    separate(`physical-output`, c("delete", "year"), "=") %>%
    filter(year == 2075,
           region == "USA",
           Units == "EJ",
           technology == "corn ETJ" | technology == "FT biojet"| technology == "soybean renewable diesel"| technology == "FT biofuel RD"
           | technology == "corn ethanol refining"| technology == "corn ethanol renewable diesel"| technology == "renewable diesel FT") %>%
    group_by(scenario) %>%
    mutate(value = sum(value)) %>%
    select(-c(sector, subsector, technology, output, Units, delete)) %>%
    distinct()

  # Convert to factors
  df_filt$class <- as.factor(df_filt$class)

  # Regression dataset
  df_regr <- subset(df_filt, select = c(
    "CornEth_gas_coef", "CornEth_elec_coef", "CornEth_DDGS", "CornEth_cost",
    "FT_coef", "FT_cost","LN1_forest_grass_crop_pasture",
    "LN2_forest_grass_crop", "LN2_man_unman_pasture", "LN3_crops",
    "LN3_man_unman_forest",
    "CornETJ_gas_coef", "CornETJ_elec_coef", "CornETJ_cost",
    "CornETJ_h2_coef", "CornETJ_rcfe_coef", "soybean_rd_high_cost",
    "soybean_rd_high_bmass_coef", "soybean_rd_high_gas_coef",
    "soybean_rd_high_elec_coef", "soybean_rd_high_h2_coef",
    "soybean_rd_low_cost", "soybean_rd_low_bmass_coef",
    "soybean_rd_low_gas_coef", "soybean_rd_low_elec_coef",
    "soybean_rd_low_h2_coef","class"
  ))

  # Fit CART
  fit_regr <- rpart(
    class ~ ., method = "class", data = df_regr,
    minsplit = 20,
    cp = -1
  )

  # Optional: plot
  rpart.plot(fit_regr)

  # Feature importance
  regr_importances <- fit_regr$variable.importance

  #normalize importance
  df_imp <- data.frame(
    feature = names(regr_importances),
    importance = as.numeric(regr_importances))

  normal_importance_combined_consumption <- df_imp %>%
    mutate(percent_importance = importance / sum(importance) * 100) %>%
    select(-importance) %>%
    rename("Low Extreme" = "percent_importance") %>%
    full_join(normal_importance, by = "feature") %>%
    gather(key = "param",value = "importance",`Low Extreme`, 'High Extreme') %>%
    mutate(importance = ifelse(is.na(importance), 0, importance)) %>%
    mutate(feature = gsub("CornEth_cost", "Corn ethanol non-energy cost", feature),
           feature = gsub("CornEth_gas_coef", "Corn ethanol gas coefficient", feature),
           feature = gsub("CornEth_elec_coef", "Corn ethanol electricity coefficient", feature),
           feature = gsub("CornEth_DDGS", "Corn ethanol DDGS production ratio", feature),
           feature = gsub("CornETJ_cost", "Corn ethanol-to-jet non-energy cost", feature),
           feature = gsub("CornETJ_gas_coef", "Corn ethanol-to-jet gas coefficient", feature),
           feature = gsub("CornETJ_elec_coef", "Corn ethanol-to-jet electricity coefficient", feature),
           feature = gsub("CornETJ_h2_coef", "Corn ethanol-to-jet H2 coefficient", feature),
           feature = gsub("CornETJ_rcfe_coef", "Corn ethanol-to-jet feedstock input/output coefficient", feature),
           feature = gsub("FT_cost", "FT non-energy cost", feature),
           feature = gsub("FT_coef", "FT coefficient", feature),
           feature = gsub("soybean_rd_high_cost", "Soybean HEFA-jet non-energy cost", feature),
           feature = gsub("soybean_rd_high_gas_coef", "Soybean HEFA-jet gas coefficient", feature),
           feature = gsub("soybean_rd_high_elec_coef", "Soybean HEFA-jet electricity coefficient", feature),
           feature = gsub("soybean_rd_high_h2_coef", "Soybean HEFA-jet H2 coefficient", feature),
           feature = gsub("soybean_rd_high_bmass_coef", "Soybean HEFA-jet biomass coefficient", feature),
           feature = gsub("soybean_rd_low_cost", "Soybean HEFA-RD non-energy cost", feature),
           feature = gsub("soybean_rd_low_gas_coef", "Soybean HEFA-RD gas coefficient", feature),
           feature = gsub("soybean_rd_low_elec_coef", "Soybean HEFA-RD electricity coefficient", feature),
           feature = gsub("soybean_rd_low_h2_coef", "Soybean HEFA-RD H2 coefficient", feature),
           feature = gsub("soybean_rd_low_bmass_coef", "Soybean HEFA-RD biomass coefficient", feature),
           feature = gsub("LN1_forest_grass_crop_pasture", "Logit exponent for forest/grass/crop versus pasture", feature),
           feature = gsub("LN2_forest_grass_crop", "Logit exponent for forest versus grass versus crop", feature),
           feature = gsub("LN2_man_unman_pasture", "Logit exponent for managed pasture versus unmanaged pasture", feature),
           feature = gsub("LN3_crops", "Logit exponent for crops", feature),
           feature = gsub("LN3_man_unman_forest", "Logit exponent for managed forest versus unmanaged forest", feature))


  normal_importance_combined_consumption %>%
    ggplot(aes(x = param, y = importance, fill = feature)) +
    geom_col() +
    scale_fill_manual(values = param_color_all) +
    labs(x = "",
         y = "% Feature Importance",
         title = "S-only Ensemble") +
    theme(plot.title = element_text(face="bold", size=10, hjust = 0.5)) +
    theme(panel.background = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line( size=.1, color="gray"),
          panel.grid.major.y = element_line( size=.1, color="gray"),
          plot.title = element_text(face="bold", size=20, hjust = 0.5),
          axis.title.x = element_text(size=14),
          axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
          axis.title.y = element_text(size=14),
          axis.text.y  = element_text(size=14),
          strip.text = element_text(size=14),
          legend.title = element_blank(),
          legend.text = element_text(size = 14)) +
    guides(fill = guide_legend(ncol = 1))

  ggsave("Extreme Feature Importance supply.png", dpi=600/2, width=3000/300, height=2500/300)



# ============================================================================
# ============================================================================
#### Supplemental: Biofuel production over time ####

  # Supply and Demand
  bio_prod_refined <- bio_prod %>%
    filter(Units == "EJ",
           region == "USA",
           year > 2021, year < 2080,
           sector == "FT biofuel RD" | sector == "FT biojet" |
             sector == "cellulosic ethanol" | sector == "corn ETJ jet fuel" | sector == "corn ethanol" |
             sector == "corn ethanol renewable diesel" | sector == "rapeseed biodiesel" | sector == "rapeseed renewable diesel" |
             sector == "rapeseed renewable diesel jet fuel" | sector == "soybean biodiesel" |
             sector == "soybean renewable diesel" | sector == "soybean renewable diesel jet fuel")  %>%
    select(scenario, sector, year, value) %>%
    distinct()


  bio_prod_refined_mean <- bio_prod_refined %>%
    mutate(sector = gsub("corn ETJ jet fuel", "Corn Ethanol Jet Biofuel", sector),
           sector = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", sector),
           sector = gsub("rapeseed renewable diesel jet fuel", "Rapeseed Jet Biofuel", sector),
           sector = gsub("rapeseed renewable diesel", "Rapeseed Biodiesel", sector),
           sector = gsub("rapeseed biodiesel", "Rapeseed Biodiesel", sector),
           sector = gsub("soybean biodiesel", "Soybean Biodiesel", sector),
           sector = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", sector),
           sector = gsub("cellulosic ethanol", "Cellulosic Ethanol", sector),
           sector = gsub("corn ethanol renewable diesel", "Corn Ethanol", sector),
           sector = gsub("corn ethanol", "Corn Ethanol", sector),
           sector = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", sector),
           sector = gsub("soybean renewable diesel", "Soybean Biodiesel", sector)) %>%
    group_by(sector, year) %>%
    mutate(value = mean(value)) %>%
    distinct(sector, year, value)

  bio_prod_refined_mean %>%
    ggplot() +
    geom_bar(data=bio_prod_refined_mean, aes(x=year, y=value, fill=sector), stat="identity") +
    scale_fill_manual(values = biofuel_tech_all_color) +
    theme(panel.spacing = unit(3, "lines")) +
    scale_x_continuous(breaks = seq(2025, 2075, 5)) +
    ggtitle( "SD Ensemble" ) +
    xlab("") +
    ylab("EJ") +
    theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
    theme(panel.background = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line( size=.1, color="gray"),
          panel.grid.major.y = element_line( size=.1, color="gray"),
          plot.title = element_text(face="bold", size=30, hjust = 0.5),
          axis.title.x = element_text(size=20),
          axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
          axis.title.y = element_text(size=20),
          axis.text.y  = element_text(size=14),
          strip.text = element_text(size=20),
          legend.title = element_blank(),
          legend.text = element_text(size = 20)) -> suppl1a

  ggsave("Biofuel Production in the USA demand.png", dpi=600/2, width=4000/300, height=2000/300)



  # Supply Only
  bio_prod_refined <- bio_prod_cont %>%
    filter(Units == "EJ",
           region == "USA",
           year > 2021, year < 2080,
           sector == "FT biofuel RD" | sector == "FT biojet" |
             sector == "cellulosic ethanol" | sector == "corn ETJ jet fuel" | sector == "corn ethanol" |
             sector == "corn ethanol renewable diesel" | sector == "rapeseed biodiesel" | sector == "rapeseed renewable diesel" |
             sector == "rapeseed renewable diesel jet fuel" | sector == "soybean biodiesel" |
             sector == "soybean renewable diesel" | sector == "soybean renewable diesel jet fuel")  %>%
    select(scenario, sector, year, value) %>%
    distinct()


  bio_prod_refined_mean <- bio_prod_refined %>%
    mutate(sector = gsub("corn ETJ jet fuel", "Corn Ethanol Jet Biofuel", sector),
           sector = gsub("FT biojet", "Fischer-Tropsch Jet Biofuel", sector),
           sector = gsub("rapeseed renewable diesel jet fuel", "Rapeseed Jet Biofuel", sector),
           sector = gsub("rapeseed renewable diesel", "Rapeseed Biodiesel", sector),
           sector = gsub("rapeseed biodiesel", "Rapeseed Biodiesel", sector),
           sector = gsub("soybean biodiesel", "Soybean Biodiesel", sector),
           sector = gsub("FT biofuel RD", "Fischer-Tropsch Renewable Diesel", sector),
           sector = gsub("cellulosic ethanol", "Cellulosic Ethanol", sector),
           sector = gsub("corn ethanol renewable diesel", "Corn Ethanol", sector),
           sector = gsub("corn ethanol", "Corn Ethanol", sector),
           sector = gsub("soybean renewable diesel jet fuel", "Soybean Jet Biofuel", sector),
           sector = gsub("soybean renewable diesel", "Soybean Biodiesel", sector)) %>%
    group_by(sector, year) %>%
    mutate(value = mean(value)) %>%
    distinct(sector, year, value)

  bio_prod_refined_mean %>%
    ggplot() +
    geom_bar(data=bio_prod_refined_mean, aes(x=year, y=value, fill=sector), stat="identity") +
    scale_fill_manual(values = biofuel_tech_all_color) +
    theme(panel.spacing = unit(3, "lines")) +
    scale_x_continuous(breaks = seq(2025, 2075, 5)) +
    ggtitle( "S-only Ensemble" ) +
    xlab("") +
    ylab("EJ") +
    theme(plot.title = element_text(face="bold", size=14, hjust = 0.5)) +
    theme(panel.background = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_line( size=.1, color="gray"),
          panel.grid.major.y = element_line( size=.1, color="gray"),
          plot.title = element_text(face="bold", size=30, hjust = 0.5),
          axis.title.x = element_text(size=20),
          axis.text.x  = element_text(size=14, vjust = 0.5, angle = 45),
          axis.title.y = element_text(size=20),
          axis.text.y  = element_text(size=14),
          strip.text = element_text(size=20),
          legend.title = element_blank(),
          legend.text = element_text(size = 20)) -> suppl1b

  ggsave("Biofuel Production in the USA supply.png", dpi=600/2, width=4000/300, height=2000/300)


  ### combining for paper ###
  (suppl1a | suppl1b) +
    plot_layout(guides = "collect") +
    plot_annotation(
      title = "Mean USA Biofuel Production",
      tag_levels = "a",
      theme = theme(
        plot.title = element_text(
          size = 28,      # Increase as desired (e.g., 30 or 32)
          face = "bold",
          hjust = 0.5
        ),
        plot.tag = element_text(
          size = 20,
          face = "bold"
        )
      )
    )

  ggsave("suppl1.png", dpi=600/2, width=6000/300, height=2000/300)
# ============================================================================
