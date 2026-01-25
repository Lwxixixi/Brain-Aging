#!/bin/bash
#SBATCH --job-name=gwas             # Job name
#SBATCH --output=%j.out             # Stdout (%j expands to jobId)
#SBATCH --error=%j.err              # Stderr (%j expands to jobId)
#SBATCH --partition=cpu
#SBATCH --nodes=1                   # Number of nodes requested
#SBATCH --ntasks=5
#SBATCH --cpus-per-task=2
#SBATCH --time=100:00:00             # walltime

chr=$1
#chr=22
##
plink2 \
--pfile /home/u2012tj0655/ukb/cleanUKB/impt/eur/ukb22828_eur_chr${chr} \
--memory 2000 \
--remove /home/u2012tj0655/ukb/sampleinfo/ukb_eur.rmid \
--glm hide-covar cols=chrom,pos,ref,alt,a1freq,nobs,beta,se,p,err \
--vif 100000000 \
--covar /home/u2012tj0655/ukb/sampleinfo/age_gap_phenotype_covariance/age_gap_covariable.txt \
--pheno /home/u2012tj0655/ukb/sampleinfo/age_gap_phenotype_covariance/age_gap_phenotype.txt \
--covar-variance-standardize \
--covar-name brain_true_age sex age_sex_interaction age_squared age_squared_sex_interaction BV_2 gen_batch gen_PC1 gen_PC2 gen_PC3 gen_PC4 gen_PC5 gen_PC6 gen_PC7 gen_PC8 gen_PC9 gen_PC10 \
--out ukb_chr${chr}


#for chr in {1..22}; do
#sbatch -J gwas.c${chr} 1_run_gwas.sh ${chr}
#done
