argv <- commandArgs(T)
if(length(argv) != 2){stop("Rscript $0 [Taxon_count.tsv] [out_file]
NA is set to 0 then plus 1 to the whole reads count matrix")}

# Configure
Sample_ID_File <- "/fs/projects/inouye_fr2_2016/Owen/7Kgwas/stool_microbiome/data/samples_matched_microbiome_FID.txt"
Sample_Size_File <- "/fs/projects/inouye_fr2_2016/Owen/7Kgwas/stool_microbiome/data/sample_size.txt"
Total_reads_cutoff <- 4e5 # sample size, not the number of reads annotated, 2019-11-28
Taxon_reads_cutoff <- 10
Taxon_occurrence_cutoff <- 0.25

library(data.table)
#library(biomformat)
#library(GenABEL)
library(compositions)

# take first column as the rownames
dt.to.matrix <- function(x) {
  x <- as.data.frame(x)
  x <- x[!is.na(x[, 1]), ]
  rownames(x) <- x[,1]
  x <- as.matrix(x[,-1])
  x
}

sample_info <- fread(Sample_ID_File)
reads <- fread(Sample_Size_File)
genus_counts <- fread(argv[1])

colnames(genus_counts) <- gsub(" +", "_", colnames(genus_counts))
genus_counts$Barcode <- gsub(".txt", "", genus_counts$Barcode)

# Melt to long format for processing and analysis
genus_counts <- melt(genus_counts, id.vars="Barcode", variable.name="Taxon", value.name="counts")
# keep sample with FID
genus_counts <- genus_counts[Barcode %in% sample_info$Barcode]
# set NA to 0
genus_counts[is.na(counts), counts:=0]

# We probably want to use blanks/other samples  to subtract background noise / contamination later
# Remove samples with low read numbers, total_classified_reads < 4E5, 
# reads <- genus_counts[, .(total=sum(counts, na.rm=T)), by = .(Barcode)]
genus_counts <- genus_counts[reads[total > Total_reads_cutoff], on = .(Barcode), names(genus_counts), with=FALSE] # semi join

# conventional relative abundance
genus_counts[, abundance_ra := counts / sum(counts), by = .(Barcode)] # relative abundance, sum to 1
# remove 0 from reads count so all have leagal log transform
# Calculate relative abundances for CLR
genus_counts[, counts := counts + 1]
genus_counts[, abundance := counts / sum(counts), by = .(Barcode)]

# keep OTUs present in at least 25% samples with 10 or more reads count
occurrence <- genus_counts[, .(prop_present = sum(counts > Taxon_reads_cutoff)/.N), by = .(Taxon)]
genus_counts <- genus_counts[occurrence[prop_present > Taxon_occurrence_cutoff], on = .(Taxon), names(genus_counts), with=FALSE]

# Centre-log ratio transform relative abundances to remove bias introduced by compositional data
ra <- dcast(genus_counts, Barcode ~ Taxon, value.var="abundance")
ra <- dt.to.matrix(ra)
clr_ra <- clr(acomp(ra, total=1)) # acomp class used here because abundances sum to 1, but not all OTUs analysed
clr_ra <- as.data.table(clr_ra[,], keep.rownames="Barcode")
clr_ra <- melt(clr_ra, id.vars="Barcode", variable.name="Taxon", value.name="clr_abundance")
genus_counts <- merge(genus_counts, clr_ra, by=c("Barcode", "Taxon")) 
# convert Barcode -> FID for gwas
genus_counts <- merge(genus_counts, sample_info, by.x="Barcode", by.y="Barcode")

# Write out table for gwas 
fwrite(dcast(genus_counts, Taxon ~ FID, value.var="clr_abundance"), file=argv[2], sep="\t")

# output relative abundance 
fn <- gsub("_.*", "", argv[1])
fwrite(dcast(genus_counts, Taxon ~ FID, value.var="abundance_ra"), file=paste0(fn, "_abd.txt"), sep="\t")
