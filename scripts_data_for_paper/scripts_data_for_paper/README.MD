Contact: Abigail Birnbaum (abigail.birnbaum@pnnl.gov)
Last updated: 2026-12-14

# Bioenergy uncertainty quanification workflow

The scripts contained in this repository do the following:
* For factors varied using specified distributions: creates a set of $M$ samples using LHS technique across the parameter space for each scenario (Python)
* Saves each sampled factor as CSV (Python)
* Converts each CSV file into corresponding XML add-on files (this part is done using the gcamdata package in R)
* Generates configuration files using the add-ons (Python). This functionality also allows for adding on discretely varied factors.
* We also include scripts used to run GCAM, process GCAM queries, and produce the figures in our associated paper.

## Description of the files in this repository:

### Scripts

#### Scripts used to generate XML and configuration files for all scenarios
* `file_paths_and_consts`: Used to specify all inputs related to scenario ensemble generatio. Holds necessary constants and variable names. We've included examples for the two ensembles in our associated paper (SD and S-Only which each generate configuration files for 600 scenarios) 
* `param_sampling.py`: Reads scenario file and generates corresponding csv file of samples.
* `sampling_utils.py`: functions for continuous factor sampling. For continuous factors: normal, uniform, gamma, triangular, and lognormal are currently included.
* `convert_csv_to_xml.R`: Reads generated scenario-sample CSV files and creates corresponding XML files. These files will be put in the ADDON_DIR when running GCAM
* `gen_config.py`: Generates configuration files using the add-on XMLs
* `run_generation_pipeline.sh`: shell script for running pipeline (param_sampling.py, convert_csv_to_xml.R, gen_config.py in order).

#### Script used to run GCAM on HPC
* `run_gcam.sh`: shell script for running GCAM in parallel on HPC after first running pipeline.

#### Scripts used to run GCAM queries on HPC
* `generate_beto_uq_queries.R: R script for running queries on GCAM databases; list of queries is in beto_uq_queries.xml
* `merge_beto_uq_queries.R: R script for compiling queries across GCAM scenarios after being generated using generate_beto_uq_queries.R
* `run_beto_uq_queries_part1.sh and run_beo_uq_queries_part2.sh: shell scripts for running GCAM queries on HPC after creating GCAM databases.

#### Scripts used to analyze output in GCAM queries


### Data

* `sampled_factors_output_ensemble_sd: CSV file containing sampled values for each scenario for the Supply + Demand ensemble 
* `sampled_factors_output_ensemble_sonly: CSV file containing sampled values for each scenario for the Supply-Only ensemble

# UPDATES:
* One can change configuration settings by changing appropriate variables in `file_paths_and_consts.py`

# REQUIRED PYTHON PACKAGE:
* Python version 3.10.14
  * pandas
  * scipy
  * einops
* R version 4.4.1
  * devtools
  * dplyr
  * gcamdata
  * reticulate (for reading in variables from file_paths_and_consts.py)

# THINGS TO CONSIDER:
* if same configs are created again after running GCAM with them once, a pre-existing database is already there.
* Note: if you receive the following error "namespace 1.0.6 is already loaded, but >= 1.1.1 is required" when running on cluster, resolve by launch R, navigate to gcamdata directory, run renv::restore. Exit R and then run pipeline.
* When adding new parameters to be sampled, an easy way to create the input file needed in input_csv_path is to extract a table containing the desired parameter from the GCAM data system right before the table is read into a gcamdata XML. First, locate the gcamdata XML file containing the desired parameter. Then, in the GCAM data system, open the R chunk in which the XML file is generated (the R file name should contain the name of the XML followed by _xml). Load the inputs to this chunk by running all_data <- load_from_cache(inputs_of("module_name")) and retrieve the desired data table using the get_data function as shown at the start of the chunk. Make any desired changes to the table (e.g., filtering to a specific region) and save the table as a CSV. Note that some parameters (e.g., certain technology costs and coefficients) are provided in the global-technology-database by default. For these parameters, additional changes to the gcamdata table will be needed (e.g., adding a region column). Ensure that the final CSV contains the correct order of columns for the Model Interface header that will be used to convert the CSV to XML (column names can be found in the LEVEL2_DATA_NAMES object in gcamdata).