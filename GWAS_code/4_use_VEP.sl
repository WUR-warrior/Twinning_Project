#!/bin/bash

#SBATCH --account=
#SBATCH --job-name=4_run_VEP
#SBATCH --time=00-01:30:00
#SBATCH --mem=20G
#SBATCH --output=logs/out_VEP.out
#SBATCH --error=logs/err_VEP.err

module load VEP  #/113.3-GCC-11.3.0-Perl-5.34.1

INPUT_DIR=Analyses
INPUT_FILE=${INPUT_DIR}/maf001_dz.vcf.gz

OUTPUT_FILE=maf001_dz_dam_out.txt

LANG=C perl -e exit

## run vep
vep --format vcf --vcf ${INPUT} --dir_cache vep-cache --species bos_taurus --offline --output_file ${OUTPUT_FILE} --cache --symbol --numbers --sift b --verbose --variant_class --force_overwrite

## filter output
filter_vep -i ${OUTPUT_FILE} -format tab --force_overwrite -o HIGH_or_SIFT_${OUTPUT_FILE} --filter "(SYMBOL) and ((IMPACT is HIGH) or (IMPACT is MODERATE))"

# module purge
