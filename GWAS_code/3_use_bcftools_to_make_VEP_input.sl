#!/bin/bash
#
#           Make vcf files for top SNP
#
#SBATCH --account=
#SBATCH --job-name=3_make_VEP_input
#SBATCH --time=00-10:00:00
#SBATCH --mem=3G
#SBATCH --output=logs/Off_out_3_%j.out
#SBATCH --error=logs/Off_err_3_%j.err
#
# Code to extract imputed sequence for animals for GWAS
#
echo "Start time: $(date)"
#
## To run: sbatch 1a_make_files_additive.sl trait
#

INPUT_SNP=snp_for_bcftools.tsv
INPUT_VCF=vcf.vcf.gz

##Change output file name very time!!
OUTPUT_VCF=maf001_dz.vcf.gz

module load BCFtools/1.22-GCC-12.3.0

bcftools view -Oz -o ${OUTPUT_VCF} -s sample -R ${INPUT_SNP} ${INPUT_VCF}
bcftools index ${OUTPUT_VCF}


module purge
