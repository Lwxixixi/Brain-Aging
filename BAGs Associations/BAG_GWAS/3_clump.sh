## clump for independent and significant loci
trait=brain_age_gap
#
plink1.9 \
--allow-no-sex \
--bfile /home/u2012tj0655/ukb/cleanUKB/impt/eurld5k/ukb_eur5k \
--clump ukb_${trait}.assoc \
--clump-field P \
--clump-kb 10000 \
--clump-p1 5e-8 \
--clump-p2 1e-5 \
--clump-r2 0.1 \
--clump-range /home/u2012tj0655/opt/app/glist-hg19 \
--clump-snp-field SNP \
--out ukb_${trait}
