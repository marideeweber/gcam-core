#File created by: Zakaria LastName, Abigail Birnbaum, Taryn Waite
#Last Updated: 06/17/2025
#gen_config.py

# This python script is the final in the pipeline to produce GCAM scenarios to run for a bioenergy-focused uncertainty characterization.
# This script generates the configuration files for the scenarios that will be run.
# Before running this script, check out the README and make sure you've modified file_paths_and_consts.py appropriately.
# To run the full pipeline, run the commands in the run_generation_pipeline shell script.

#Import Packages
import os #functions related to operating system
import xml.etree.ElementTree as ET #for XML processing
import pandas as pd #dataframe analysis
import itertools #creating iterators 
#specific files for this project
from file_paths_and_consts import * #python script with relevant constants and file paths to use for ensemble

#read in scenario_file to identify names of scenarios
scenario_df = pd.read_csv(sampled_factors_csv_name)
scenario_df['scenario_lim'] = scenario_df['scenario'].str.split('_sample').str[0]
scenario_list = scenario_df.scenario_lim.unique()

#get list of discrete factors
discrete_factors_names = list(discrete_factors_dict.keys())
#get list of continuous factors
addon_factors = list(cont_factors_dict.keys()) + list(cont_factors_joint_vary_dict.keys()) #list of continuous factors

print('Generating configuration file for running batch GCAM jobs....')

#create directory for output if it doesn't exist already
if not os.path.isdir(OUTPUT_DIR): #if directory for  output doesn't exist, create it
   os.makedirs(OUTPUT_DIR)

#if config_files directory does not already exist, create it
if not os.path.isdir(config_file_path):
   os.makedirs(config_file_path)

for scen in scenario_list[:]: #loop through scenarios  
    
    #path to store extra outputs
    #if not os.path.isdir(EXTRA_OUTPUT_DIR+scen): #if directory for extra output doesn't exist, create it
    #    os.makedirs(EXTRA_OUTPUT_DIR+scen)

    for n_samp in range(num_samples): #loop through samples
        scen_description = scen+'_sample_'+str(n_samp+1)

        #add in tree
        tree = ET.parse(base_config_file) #use base configuration file for that scenario
        root = tree.getroot()

        #set output database name
        for elem in root[0].iter():
            if 'name' in elem.attrib:
                if elem.attrib['name'] == 'xmldb-location':
                    elem.text = OUTPUT_DIR+database_prefix+scen_description
                #else:
                #    if 'write-output' in elem.attrib: #if it is an attribute that we can write output for
                #        elem.text = EXTRA_OUTPUT_DIR+scen+'/' + elem.text
                        
        #set scenario name
        for elem in root[2].iter():
            if 'name' in elem.attrib:
                if elem.attrib['name'] == 'scenarioName':
                    elem.text = scen_description

        #update stop period to specified stop year
        for elem in root[4].iter():
            if 'name' in elem.attrib:
                if elem.attrib['name'] == 'stop-period':
                    elem.text = str(-1)
                elif elem.attrib['name'] == 'stop-year':
                    elem.text = str(stop_year)

        #add on XML files for discrete factors
        added_discrete_components = []
        for i in range(len(discrete_factors_names)):
            factor_name = discrete_factors_names[i]
            factor_level = scenario_df[scenario_df.scenario_lim==scen][factor_name].iloc[0]
            nxml = len(discrete_factors_xml_dict[factor_name][factor_level]) #how many XMLs to read in for given discrete factor/level
            
            #now add into XML
            for i_xml in range(nxml):
                addon_scenario_component_element = ET.SubElement(root[1],'Value',name=factor_name+'_'+str(i_xml)) 
                addon_scenario_component_element.text = discrete_factors_xml_dict[factor_name][factor_level][i_xml]
                added_discrete_components.append(addon_scenario_component_element) #add to addon_components list (for removal later)

        #add on XML files for continuous samples
        added_cont_components = []
        for addon in addon_factors:  
            addon_scenario_component_element = ET.SubElement(root[1],'Value',name=addon) 
            addon_scenario_component_element.text = ADDON_DIR+scen+'_'+addon+'_sample_'+str(n_samp+1)+'.xml'
            added_cont_components.append(addon_scenario_component_element) #add to addon_components list (for removal later)

        
        ET.indent(tree, space="\t", level=0)

        tree.write(config_file_path+config_prefix+scen_description+'.xml')

        for comp in added_discrete_components:
            root[1].remove(comp)
        for comp in added_cont_components:
            root[1].remove(comp)
        
print('Config creation done')

