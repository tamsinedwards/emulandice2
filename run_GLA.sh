#!/bin/bash
#
# Run emulandice2 full analysis for GLA
#
# build emulator: Rscript ...
# predict: ./emulandice_steer.sh ...
#
# ./run_GLA.sh -y final_year [-c config] [-d build_date] [-t build | predict] [-n out_name]
#
# Must set:
# -y final_year: 2100, 2150 or 2300
#
# Options:
# -c config: YML file in ./inst -> if not set uses default name in emulator_build.R
#            Note arg sets one YML file for all regions
# -d build_date: YYMMDD -> if not set, uses today's date to write and/or use .RData file
#    i.e. only specify build_date if running predict on older build files
# -t type: build/predict -> if not set, runs both build and predict stages
# -n out_name: -> if set, appends out_name to outdir
#______________________________________________________

# SSP list if predicting
ssp_list="ssp119 ssp126 ssp245 ssp370 ssp534-over ssp585"
#ssp_list="ssp126 ssp370 ssp585"

# IPCC AR6: FaIR 2LM for predictions
gsat_file=twolayer_SSPs.h5

# Specify emulandice2 and results directories
# Config file must be in package directory ./inst
# Predict call assumes emulator build .RData file is in package directory ./data-raw
# and looks for climate netcdf/hcdf file in gsat_dir
emulandice_dir=/Users/tamsinedwards/PROTECT/emulandice2
results_dir=/Users/tamsinedwards/PROTECT/RESULTS
gsat_dir=/Users/tamsinedwards/PROTECT/gsat

#______________________________________________________

echo
echo "Running emulandice2 GLA..."
echo

usage_string="Usage: ./run_GLA.sh -y final_year [-c config] [-d build_date] [-t build | predict] [-n out_name]"

while getopts "y:c:d:t:n:" opt; do
    case $opt in
        y) final_year=$OPTARG; echo "Year: $final_year" ;;
        c) config=$OPTARG ;;
        d) build_date=$OPTARG ;;
        t) run_type=$OPTARG ;;
        n) out_name=$OPTARG ;;
        \?) echo $usage_string; exit 1 ;;
    esac
done

if [ $# -eq 0 ]; then
    echo "No arguments provided. Must provide at least the final year."
    echo $usage_string
    exit 1
fi

if [ $# -eq 1 -o $# -eq 3 -o $# -eq 5 -o $# -eq 7 -o $# -eq 9 ]; then
    echo "Wrong syntax: expected even number of arguments."
    echo $usage_string
    exit 1
fi

if [ $# -gt 10 ]; then
    echo "Too many arguments."
    echo $usage_string
    exit 1
fi

if [ "$final_year" != 2100 -a "$final_year" != 2150 -a "$final_year" != 2300 ]
then
     echo "Incorrect final year argument: please choose from 2100, 2150 or 2300"
     exit 1
fi

# Today's date
now=$(date +'%y%m%d')

# Build date defaults to today if not given
build_date="${build_date:-$now}"

# Seed for prediction
seed=2024

run_type="${run_type:-"build and predict"}"
echo "Run type:" $run_type

# Dated name for directory
outdir="$results_dir"/"$now"_GLA_ALL_"$final_year" # all regions in one directory

# Append name if given
if [[ -n "$out_name" ]]; then
  outdir="$outdir"_"$out_name"
fi
echo "Output dir:" $outdir

########################################
# REGION LOOP
########################################

# Use scree YAML for most regions
# Selected regions (must zero-pad to 2 digits, e.g. 01):
#my_list=(03 19) # very big regions: > 6 cm SLE
#my_list=(01 03 04 05 07 09 17 19) # largest regions: >= 1 cm SLE

# Use scree_low YAML for these regions
skip_list=(11 18)
#my_list=(11 18)

# Region loop:
for region in $(seq -f "%02g" 1 19) # all regions
#for region in "${my_list[@]}" # list
  do

  # Skip skip list
  #if [[ ${skip_list[@]} =~ $region  ]]; then
  #continue
  #fi

  echo
  echo "region RGI: $region"

  ########################################
  # BUILD
  ########################################

  if [[ "$run_type" != "predict" ]]
  then

    echo
    echo run GLA: build
    echo

    # Use default file in package if not specified
    if [ "$config" != "" ]; then
      echo "Build configuration file:" "./inst/"$config
      echo
    fi
    if [ "$config" = "" ]; then
      echo "Build configuration file not specified: using default file in" "./inst/"
      echo
    fi

    # RUN EMULANDICE2 EMULATOR BUILD
    Rscript --vanilla -e "library(emulandice2)" -e "source('emulator_build.R')" GLA $region $final_year $config

  fi

  ########################################
  # PREDICT
  ########################################

  if [[ "$run_type" != "build" ]]
  then

    echo
    echo run GLA: predict
    echo

    echo "FaIR GSAT file:" $gsat_file
    echo "SSPs:" $ssp_list

    build_file="GLA_RGI"$region"_"$final_year"_"$build_date"_EMULATOR.RData"
    echo "Build file:" ./data-raw/"$build_file"
    echo

    for ssp in $ssp_list
      do

      echo "Scenario:" $ssp

      # RUN EMULANDICE2 PREDICT SSP
      ./emulandice_steer.sh GLA RGI"$region" ./data-raw/"$build_file" "$gsat_dir"/"$gsat_file" $ssp ./out/GLA_RGI"$region"_"$final_year"_"$ssp"/ $seed GLA_RGI"$region"_"$final_year"_"$ssp"

    done
  fi

done

# Won't move if predictions exist already
mkdir $outdir
mv "$emulandice_dir"/out/GLA* $outdir
if [[ "$run_type" != "predict" ]]; then
  mv "$emulandice_dir"/data-raw/GLA*.RData $outdir
fi
