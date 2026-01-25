ukbTrait=brain_age_gap
plinktest=glm.*


cat ukb_${ukbTrait}_chr1.${ukbTrait}.${plinktest} | awk -v FS="\t" -v OFS="\t" 'BEGIN {print "SNP", "CHR", "BP", "Ref", "Alt", "A1", "EAF", "N", "Beta", "Se", "P", "Err"}; NR > 1  {print $3, $1, $2, $4, $5, $6, $7, $8, $9, $10, $11, $12}' >  ukb_${ukbTrait}.assoc
for chr in {2..22}; do
cat ukb_${ukbTrait}_chr${chr}.${ukbTrait}.${plinktest} | awk -v FS="\t" -v OFS="\t" 'NR > 1  {print $3, $1, $2, $4, $5, $6, $7, $8, $9, $10, $11, $12}' >>  ukb_${ukbTrait}.assoc
done

