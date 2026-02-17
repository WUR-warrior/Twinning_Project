#!/bin/bash
#
#SBATCH --account=
#SBATCH --job-name=2_run_bolt
#SBATCH --time=14-00:00:00
#SBATCH --mem=60G
#SBATCH --output=logs/out_2_covar_%j.out
#SBATCH --error=logs/err_2_covar_%j.err

  #################################################
  # Code to run GWAS on using Bolt-LMM with a 50k #
  # set of markers in the GRM.                    #
  #################################################

echo "Start time: $(date)"

# To run: sbatch 2_run_bolt.sl trait

# Set up

WRKDIR=GWAS
cd ${WRKDIR}

## Trait is the twinning trait (eg mz or dz - lower case). This is entered as an argument. 
TRAIT=$1

INDIR_ADD=GWAS/Genos/p1_full_set_filtered

INPRE_ADD=all_chr_filtered_add_maf001

PHENO=GWAS/Phenos/${TRAIT}_pheno.tsv
COVAR=GWAS/Covariates/Con_cov_con_${TRAIT}.tsv
OUTDIR=GWAS/Results/${TRAIT}

mkdir -p ${OUTDIR}
cd ${OUTDIR}

module load BOLT-LMM/2.5-foss-2023a

GENSPRE_ADD=${INDIR_ADD}/${INPRE_ADD}
GENSPRE_REC=${INDIR_REC}/${INPRE_REC}

GRM_POS=allchr.snplist

echo "Generating code lines to run GWAS for traits across all animals..."

OUTPRE_ADD=maf001_add.boltlmminf

AKS_TO_REMOVE=GWAS/Phenos/${TRAIT}_remove.tsv

## Additive bolt run
bolt --Nautosomes=29 --bfile=${GENSPRE_ADD} --phenoFile=${PHENO} --phenoCol=${TRAIT} --covarFile=${COVAR} --covarCol Herd --covarMaxLevels 4000 --numLeaveOutChunks 500 --lmmInfOnly --numThreads 5 --modelSnps ${GRM_POS} --statsFile=${OUTPRE_ADD}.txt > ${OUTPRE_ADD}.std.out

echo "End time: $(date)"
