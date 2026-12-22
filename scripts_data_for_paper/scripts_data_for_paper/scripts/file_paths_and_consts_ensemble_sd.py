### This python script contains all of the information required to run a GCAM scenario ensemble###
### Varying: socioeconomics, corn ethanol parameters, FT parameters, ethanol blendwall,
### corn ETJ parameters, soybean rd parameters

##############################################################################################
########################### Paths to directories and name prefixes ###########################
##############################################################################################

#path to ensemble directory
ensemble_name = 'ensemble_sd_20260821'
ensemble_dir = '/rcfs/projects/beto_uq/ensemble_generation/'+ensemble_name+'/'

#path to GCAM directory. This needs to exist already.
GCAM_DIR = '/rcfs/projects/beto_uq/beto_uq_paper/'

#path to where CSVs are saved
CSV_SAVE_DIR = ensemble_dir+'CSV_outputs/'

#path to where XML addons should be stored (will be created by the code if it doesn't exist yet)
ADDON_DIR = ensemble_dir+'cont_factors_xml/'

#where to store configuration files (will be created by the code if it doesn't exist yet)
config_prefix = 'config_' #prefix for configuration file
config_file_path = ensemble_dir+'config_files/'

#output directory location (will be created by the code if it doesn't exist yet)
database_prefix = 'db_' #prefix for output database
OUTPUT_DIR = ensemble_dir+'gcam_output/databases/'

#extra output (will be created by the code if it doesn't exist yet)
#EXTRA_OUTPUT_DIR = ensemble_dir+'gcam_output/extra_output/'

#config file to base ensemble on
base_config_file = ensemble_dir+'base_config_files/configuration_ref.xml'

#save CSV of scenario assumptions
sampled_factors_csv_name = 'sampled_factors_output_'+ensemble_name+'.csv'

##############################################################################################
############### CREATE DICTIONARIES OF SAMPLED DISCRETE AND CONTINUOUS FACTORS ###############
##############################################################################################

#define list for each discrete factors - make sure there are no "_" in names!
pop_gdp = ['ssp1','ssp2','ssp3','ssp4','ssp5']
eth_blendwall = ['10pct','15pct','20pct']
gas_demand = ['swrt1','swrt2']

#dictionary of discrete factors. Key is name of factor, value is list of levels for that factor.=
discrete_factors_dict = {
    'pop_gdp':pop_gdp,
    'eth_blendwall':eth_blendwall,
    'gas_demand':gas_demand
    }
                         
#second list is continuous factors                
cont_factors_list = [
    'CornEth_cost','CornEth_gas_coef','CornEth_elec_coef','CornEth_DDGS',
    'CornETJ_cost','CornETJ_gas_coef','CornETJ_elec_coef','CornETJ_h2_coef','CornETJ_rcfe_coef',
    'FT_cost','FT_coef',                 
    'soybean_rd_high_cost','soybean_rd_high_gas_coef','soybean_rd_high_elec_coef',
    'soybean_rd_high_h2_coef','soybean_rd_high_bmass_coef',
    'soybean_rd_low_cost','soybean_rd_low_gas_coef','soybean_rd_low_elec_coef',
    'soybean_rd_low_h2_coef','soybean_rd_low_bmass_coef',
    'LN1_forest_grass_crop_pasture','LN2_forest_grass_crop','LN2_man_unman_pasture',
    'LN3_crops','LN3_man_unman_forest'] #,'LN4_irrigated_rainfed_crops'

#third list is continous factors that share distributions with factors in continuous list
cont_factors_joint_vary_list = []

##############################################################################################
############################### Set up disccretefactor sampling ##############################
##############################################################################################

#for each discrete factor, set up mapping to corresponding XML locations

pop_gdp_xml_path = ensemble_dir+'discrete_inputs_xml/pop_gdp/'  
pop_gdp_init_tbl = {
    'ssp1':[pop_gdp_xml_path+'socioeconomics_SSP1.xml'],
    'ssp2':[pop_gdp_xml_path+'socioeconomics_SSP2.xml'],
    'ssp3':[pop_gdp_xml_path+'socioeconomics_SSP3.xml'],
    'ssp4':[pop_gdp_xml_path+'socioeconomics_SSP4.xml'],
    'ssp5':[pop_gdp_xml_path+'socioeconomics_SSP5.xml']
                   } 
                            
eth_blendwall_xml_path = ensemble_dir+'discrete_inputs_xml/eth_blendwall/'             
eth_blendwall_init_tbl = {
    '10pct':[eth_blendwall_xml_path+'Eth_BlendWallTarget_10pct.xml'],
    '15pct':[eth_blendwall_xml_path+'Eth_BlendWallTarget_15pct.xml'],
    '20pct':[eth_blendwall_xml_path+'Eth_BlendWallTarget_20pct.xml']
                               }
                               
gas_demand_xml_path = ensemble_dir+'discrete_inputs_xml/gas_demand/'
gas_demand_init_tbl = {
    'swrt1': [gas_demand_xml_path+'ldv_1.xml'],
    'swrt2': [gas_demand_xml_path+'ldv_2.xml']
        }

discrete_factors_xml_dict = {
    'pop_gdp':pop_gdp_init_tbl,
    'eth_blendwall':eth_blendwall_init_tbl,
    'gas_demand':gas_demand_init_tbl
                        }
                         
##############################################################################################
############################## Set up continous factor sampling ##############################
##############################################################################################

#information about how many samples to run, sampling type, and where to find scenarios
num_samples = 20 #number of samples to generate per scenario
technique = 'LHC' #sampling technique to use
stop_year = 2100 #stop year for GCAM runs

#Dictionary of continuous factors to vary and their associated distributions
#Key is factor name (matches scenarios_factors_varied)
#value is list of 1. distribution type, 2. distribution parameters, 3. corresponding column in CSV_inputs file, 
#and 4. corresponding name for factor in MI headers
#and parameters and the column name with the type of parameter (i.e. coefficient or cost)
#NOTE: I went into miheaders file and manually added the headers NoMarketTechCoef and NoMarketTechCost so a CO2 market wouldn't get created.

cont_factors_dict = {
    'CornEth_cost':['lognormal',[2.35,0.08],'input.cost','TechCost'], #mean, std of LOGNORMAL     
    'CornEth_gas_coef':['normal',[0.343,0.008],'coefficient','TechCoef'], #mean,std
    'CornEth_elec_coef':['triangular',[0.027,0.037,0.05],'coefficient','TechCoef'], #min,mode,max
    'CornEth_DDGS':['triangular',[23.9,31.1,36.7],'output.ratio','StubTechFractSecOut'], #min,mode,max
    'CornETJ_cost' : ['gamma',[2.17,0.05,12.44848],'input.cost','TechCost'], #loc,scale,shape
    'CornETJ_gas_coef' : ['beta',[11.92054,18.28812,0.38,0.54],'coefficient','TechCoef'], #alpha,beta,min,max
    'CornETJ_elec_coef' : ['beta',[3.08724,4.5735,0.04,0.08],'coefficient','TechCoef'], #alpha,beta,min,max
    'CornETJ_h2_coef' : ['beta',[4.2559,3.45873,0.03,0.06],'coefficient','TechCoef'],#alpha,beta,min,max
    'CornETJ_rcfe_coef' : ['triangular',[1.01,1.06,1.14],'coefficient','TechCoef'],#min,mode,max
    'FT_cost':['beta',[3.9381,6.3479,3.1453,6.7572],'input.cost','NoMarketTechCost'], #alpha,beta,min,max
    'FT_coef':['normal',[2.0783,0.0699],'coefficient','NoMarketTechCoef'], #mean,std
    'soybean_rd_high_cost':['lognormal',[1.5605,0.1461],'input.cost','NoMarketTechCost'], #mean,std of LOGNORMAL
    'soybean_rd_high_gas_coef':['triangular',[0.04,0.08,0.1],'coefficient','NoMarketTechCoef'], #min,mode,max
    'soybean_rd_high_elec_coef':['triangular',[0.0018,0.0031,0.0092],'coefficient','NoMarketTechCoef'], #min,mode,max
    'soybean_rd_high_h2_coef':['normal',[0.15,0.02],'coefficient','NoMarketTechCoef'], #mean,std
    'soybean_rd_high_bmass_coef':['normal',[1.1601,0.0548],'coefficient','NoMarketTechCoef'], #mean,std                 
    'soybean_rd_low_cost':['normal',[1.4678,0.1328],'input.cost','NoMarketTechCost'], #mean,std
    'soybean_rd_low_gas_coef':['triangular',[0.02,0.03,0.04],'coefficient','NoMarketTechCoef'], #min,mode,max
    'soybean_rd_low_elec_coef':['triangular',[0.0022,0.0055,0.0093],'coefficient','NoMarketTechCoef'], #min,mode,max
    'soybean_rd_low_h2_coef':['normal',[0.12,0.02],'coefficient','NoMarketTechCoef'], #mean,std
    'soybean_rd_low_bmass_coef':['normal',[1.1215,0.0638],'coefficient','NoMarketTechCoef'], #mean,std                   
    'LN1_forest_grass_crop_pasture':['triangular',[0.58275,1.75,5.25],'logit.exponent','LN1_ValueLogit'], #min,mode,max
    'LN2_forest_grass_crop':['triangular',[0.075,0.75,2.25],'logit.exponent','LN2_Logit'], #min,mode,max
    'LN2_man_unman_pasture':['triangular',[0.666,2,6],'logit.exponent','LN2_Logit'], #min,mode,max
    'LN3_crops':['triangular',[0.58275,1.75,5.25],'logit.exponent','LN3_Logit'], #min,mode,max
    'LN3_man_unman_forest':['triangular',[0.41625,1.25,3.75],'logit.exponent','LN3_Logit'], #min,mode,max
    #'LN4_irrigated_rainfed_crops':['triangular',[0.291375,0.875,2.625],'logit.exponent','LN4_Logit'],#min,mode,max
    }
                     
#dictionary that matches each factor in cont_factors_joint_vary_list with the factor in cont_factors_list that
#it shares a distribution with
cont_factors_joint_vary_dict = {}
                                
#Initial tables for each continuous parameter, read in from CSV files.
#Column order should match the corresponding header in mi_headers.txt
corn_eth_csv_path = ensemble_dir+'CSV_inputs/corn_ethanol/'
ft_csv_path = ensemble_dir+'CSV_inputs/fischer_tropsch/'
soybean_rd_csv_path = ensemble_dir+'CSV_inputs/soybean_rd/'
land_logit_csv_path = ensemble_dir+'CSV_inputs/land_logit/'

cont_factor_init_tbl = {
    'CornEth_cost':corn_eth_csv_path+'CornEth_cost',
    'CornEth_gas_coef':corn_eth_csv_path+'CornEth_gas_coef',
    'CornEth_elec_coef':corn_eth_csv_path+'CornEth_elec_coef',
    'CornEth_DDGS':corn_eth_csv_path+'CornEth_DDGS',
    'CornETJ_cost':corn_eth_csv_path+'CornETJ_cost',
    'CornETJ_gas_coef':corn_eth_csv_path+'CornETJ_gas_coef',
    'CornETJ_elec_coef':corn_eth_csv_path+'CornETJ_elec_coef',
    'CornETJ_h2_coef':corn_eth_csv_path+'CornETJ_h2_coef',     
    'CornETJ_rcfe_coef':corn_eth_csv_path+'CornETJ_rcfe_coef',     
    'FT_cost':ft_csv_path+'FT_biofuel_tech_cost',
    'FT_coef':ft_csv_path+'FT_biofuel_tech_coef',
    'soybean_rd_high_cost':soybean_rd_csv_path+'soybean_rd_joint_high_cost',
    'soybean_rd_high_gas_coef':soybean_rd_csv_path+'soybean_rd_joint_high_gas_coef',
    'soybean_rd_high_elec_coef':soybean_rd_csv_path+'soybean_rd_joint_high_elec_coef',
    'soybean_rd_high_h2_coef':soybean_rd_csv_path+'soybean_rd_joint_high_h2_coef',
    'soybean_rd_high_bmass_coef':soybean_rd_csv_path+'soybean_rd_joint_high_biomass_coef',
    'soybean_rd_low_cost':soybean_rd_csv_path+'soybean_rd_joint_low_cost',
    'soybean_rd_low_gas_coef':soybean_rd_csv_path+'soybean_rd_joint_low_gas_coef',
    'soybean_rd_low_elec_coef':soybean_rd_csv_path+'soybean_rd_joint_low_elec_coef',
    'soybean_rd_low_h2_coef':soybean_rd_csv_path+'soybean_rd_joint_low_h2_coef',
    'soybean_rd_low_bmass_coef':soybean_rd_csv_path+'soybean_rd_joint_low_biomass_coef',
    'LN1_forest_grass_crop_pasture':land_logit_csv_path+'L221.LN1_ValueLogit',
    'LN2_forest_grass_crop':land_logit_csv_path+'L222.LN2_Logit_Forest',
    'LN2_man_unman_pasture':land_logit_csv_path+'L222.LN2_Logit_Pasture',
    'LN3_crops':land_logit_csv_path+'L2231.LN3_Logit_Cropland',
    'LN3_man_unman_forest':land_logit_csv_path+'L2231.LN3_Logit_Forest'
    #'LN4_irrigated_rainfed_crops':land_logit_csv_path+'L2242.LN4_Logit'
    } 
    