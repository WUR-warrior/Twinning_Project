#!/bin/bash
#
#           Make bed files for each trait/phenotype
#
#SBATCH --account=
#SBATCH --job-name=1d_PCA
#SBATCH --time=2-00:00:00
#SBATCH --mem=15G
#SBATCH --output=logs/Offs_out_1d_%j.out
#SBATCH --error=logs/Offs_err_1d_%j.err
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
OUTPRE=plink_pca_${TRAIT}
#
BFILE=GWAS/Genos/${TRAIT}/unfiltered_add/all_chr_unfiltered_add
#
#mkdir -p Genos/Dams
mkdir -p Genos/Offspring_pca/${TRAIT}
OUTDIR=Genos/Offspring_pca/${TRAIT}
mkdir -p ${OUTDIR}
#
SNP=allchr.snplist
#
echo "Genotypes to be extracted for `wc -l ${AKS}` animals."
#
module load PLINK/1.09b6.16
#
## Make trait bed files (run for each trait)
plink --cow --allow-extra-chr --chr 1-29 --memory 2048 --biallelic-only --const-fid 0 --out ${OUTDIR}/${OUTPRE} --bfile ${BFILE} --extract ${SNP} --make-rel square
#--pca
#
echo "End time: $(date)"
#
module purge
#

