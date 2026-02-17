#!/bin/bash
#
#           Make bed files for each trait/phenotype
#
#SBATCH --account=
#SBATCH --job-name=1a_make_add_files
#SBATCH --time=14-00:00:00
#SBATCH --mem=30G
#SBATCH --output=logs/Off_out_1a_%j.out
#SBATCH --error=logs/Off_err_1a_%j.err
#
# Code to extract imputed sequence for animals for GWAS
#
echo "Start time: $(date)"
#
## To run: sbatch 1a_make_files_additive.sl trait
#
WRKDIR=GWAS
cd ${WRKDIR}
#
TRAIT=$1
#
INPRE=all_chr_unfiltered_add
OUTPRE=all_chr_maf_001_add
#
BFILE=/GWAS/Genos/${INPRE} 
#
PHENOS=Phenos/${TRAIT}_pheno.tsv
#
AKS=Phenos/${TRAIT}_aks.tsv
#
mkdir -p Genos/${TRAIT}
OUTDIR=Genos/${TRAIT}/maf_001_add
mkdir -p ${OUTDIR}  
#
echo "Genotypes to be extracted for `wc -l ${AKS}` animals."
#
module load PLINK/1.09b6.16
#
## Make trait bed files (run for each trait)
plink --cow --allow-extra-chr --chr 1-29 --memory 2048 --biallelic-only --const-fid 0 --keep ${AKS} --maf 0.001 --out ${OUTDIR}/${OUTPRE} --bfile ${BFILE} --make-bed
#
echo "End time: $(date)"
#
module purge
#
