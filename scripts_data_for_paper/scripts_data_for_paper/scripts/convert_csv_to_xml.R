#File created by: Abigail Birnbaum, Taryn Waite
#Last Updated: 06/13/2025
#convert_csv_to_xml.R

# This R script is the second in the pipeline to produce GCAM scenarios to run for a bioenergy-focused uncertainty characterization.
# This script converts the CSV files to XML files to be read into GCAM.
# Before running this script, check out the README and make sure you've modified file_paths_and_consts.py appropriately.
# To run the full pipeline, run the commands in the run_generation_pipeline shell script.

#install.packages("rlang", repos='http://cran.us.r-project.org')

#first load in constants and file paths
library(reticulate) #for reading in python file
source_python('file_paths_and_consts.py')

#list of factors to vary
factor_list<-c(cont_factors_list,cont_factors_joint_vary_list) #list of factors that are varied to create XML files for

#set path to GCAMDATA path
path_to_gcamdata = paste0(GCAM_DIR,'input/gcamdata/')
setwd(path_to_gcamdata)

#load in libraries
library(devtools)
devtools::load_all()
library(gcamdata)
library(dplyr)


#Function that converts CSV to XML
  #Inputs: input_csv (path to CSV including name of file),
  #output_xml_dir (path to store output XML),
  #output_xml_name (name of output XML file),
  #var_name (header name in mi_headers.txt that matches data)
  #logit_table (bool specifying whether the variable needs to use the logit table - specific add xml data function
convert_csv_to_xml<-function(input_csv,output_xml_dir,output_xml_name,var_name, is_logit_table) {
  data<-read.csv(input_csv) #read in CSV data
  xml_file = file.path(output_xml_dir,output_xml_name) #create XML file

  #convert from csv to xml using gcamdata functions
  if(is_logit_table){
	# use the modified pipeline to add logit tables
	gcamdata::create_xml(xml_file) %>%
    gcamdata::add_logit_tables_xml(data,var_name) %>%
	add_rename_landnode_xml() %>%
    gcamdata::run_xml_conversion()
  } else{
    # use the normal pipeline to add non-logit tables
	gcamdata::create_xml(xml_file) %>%
    gcamdata::add_xml_data(data,var_name,NULL) %>%
    gcamdata::run_xml_conversion()
  }
}


##### MAIN ######

#output CSV file directory and name
#create directory "addons" if it doesn't exist
dir.create(ADDON_DIR, showWarnings = FALSE) #create directory, don't print warning if already exists
#set path to XML
output_xml_path<-ADDON_DIR

#create XML for each factor, looping through all in factor_list
for (i in 1:length(factor_list)) {
  factor_name = factor_list[[i]]

  #first get all of the CSVs for factor we're interested in
  #input CSV file directory and name
  csv_path<-paste0(CSV_SAVE_DIR,factor_name,'/')
  csv_files<-list.files(csv_path) #list of CSV files for this factor

  if (factor_name%in%names(cont_factors_dict)) {
  
  var_name<-cont_factors_dict[[factor_name]][[4]] #variable name for the factor we're making the XML for
  }
  
  else {#} (factor_name%in%cont_factors_joint_vary_dict)) {
    var_name<-cont_factors_dict[[cont_factors_joint_vary_dict[factor_name][[1]]]][[4]]
  }

  is_logit_table<-grepl("Logit", var_name) #is it a logit parameter?

  ##loop through all of the CSVs for that specific factor
  for (filename in csv_files) {
    input_file<-paste0(csv_path,filename) #load in input CSV
    output_xml_file<-paste0(strsplit(filename,'.csv'),'.xml') #set name of output XML
    #run conversion function
    convert_csv_to_xml(input_file,output_xml_path,output_xml_file,var_name, is_logit_table)
  }
}

