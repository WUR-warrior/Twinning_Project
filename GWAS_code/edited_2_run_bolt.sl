#!/bin/bash
#
#SBATCH --account=
#SBATCH --job-name=2_run_bolt
#SBATCH --time=12-00:00:00
#SBATCH --mem=30G
#SBATCH --output=logs/out_2_%j.out
#SBATCH --error=logs/err_2_%j.err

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
TRAIT=${1}

INDIR_ADD=GWAS/Genos/Dams/${TRAIT}/unfiltered_add
INDIR_REC=GWAS/Genos/Dams/${TRAIT}/unfiltered_rec

INPRE_ADD=all_chr_unfiltered_add
INPRE_REC=all_chr_unfiltered_rec

PHENO=GWAS/Phenos/dam_phens/Dams_${TRAIT}_pheno.tsv

OUTDIR=GWAS/Results/Dams_${TRAIT}

mkdir -p ${OUTDIR}
cd ${OUTDIR}

module load BOLT-LMM/2.5-foss-2023a

GENSPRE_ADD=${INDIR_ADD}/${INPRE_ADD}
GENSPRE_REC=${INDIR_REC}/${INPRE_REC}

GRM_POS=allchr.snplist

echo "Generating code lines to run GWAS for traits across all animals..."

OUTPRE_ADD=unfiltered_add.boltlmminf
OUTPRE_REC=unfiltered_rec.boltlmminf

## Additive bolt run
bolt --Nautosomes=29 --bfile=${GENSPRE_ADD} --phenoFile=${PHENO} --phenoCol=${TRAIT} --numLeaveOutChunks 500 --lmmInfOnly --numThreads 5 --modelSnps ${GRM_POS} --statsFile=${OUTPRE_ADD}.txt > ${OUTPRE_ADD}.std.out


echo "End time: $(date)"
