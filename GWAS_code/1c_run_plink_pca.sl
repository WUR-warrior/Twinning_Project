#!/bin/bash
#
#           Make bed files for each trait/phenotype
#
#SBATCH --account=
#SBATCH --job-name=1c_PCA
#SBATCH --time=2-00:00:00
#SBATCH --mem=40G
#SBATCH --output=logs/Dams_out_1c_%j.out
#SBATCH --error=logs/Dams_err_1c_%j.err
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
#CHR=${SLURM_ARRAY_TASK_ID}
#
#OUTPRE=chr${CHR}_unfiltered_add
#
# full additive bfile: /nesi/nobackup/nesi00187/fedea0/non-additive-GWAS/GWAS/Genos/p1_full_set/all_chr_unfiltered_add
# full recessive bfile: /nesi/nobackup/nesi00187/fedea0/non-additive-GWAS/GWAS/Genos/rec_p1_full_set/all_chr_unfiltered_rec
#
INPRE=all_chr_unfiltered_add
#
BFILE=GWAS/Genos/Dams/${TRAIT}/unfiltered_add/all_chr_unfiltered_add
#
#PHENOS=Phenos/dam_phens/Dams_${TRAIT}_pheno.tsv
#
#AKS=Phenos/dam_phens/Dams_${TRAIT}_aks.tsv
#
mkdir -p Genos/Dams_pca
mkdir -p Genos/Dams_pca/${TRAIT}
OUTDIR=Genos/Dams_pca/${TRAIT}
mkdir -p ${OUTDIR}
#
OUTPRE=plink_pca_${TRAIT}
#
SNP=allchr.snplist
#
echo "Genotypes to be extracted for `wc -l ${AKS}` animals."
#
module load PLINK/1.09b6.16
#
## Make trait bed files (run for each trait)
plink --cow --allow-extra-chr --chr 1-29 --memory 2048 --biallelic-only --const-fid 0 --make-rel square --extract ${SNP}  --out ${OUTDIR}/${OUTPRE} --bfile ${BFILE}
# --pca 
#
echo "End time: $(date)"
#
module purge
#
