# run it with R-3.6.3
library(data.table)
library(vegan)

# take first column as the rownames
dt.to.matrix <- function(x) {
  x <- as.data.frame(x)
  x <- x[!is.na(x[, 1]), ]
  rownames(x) <- x[,1]
  x <- as.matrix(x[,-1])
  x
}

# taxon in column, sample in row
genus_counts <- fread("G_counts.txt")
# work on samples with matched genotype and microbiota data
samples <- fread("/csc/fr_metagenome/inouye_fr2_2016/Owen/7Kgwas/stool_microbiome/data/samples_matched_microbiome_FID_clean.txt")


colnames(genus_counts) <- gsub(" +", "_", colnames(genus_counts))
genus_counts$Barcode <- gsub(".txt", "", genus_counts$Barcode)
genus_counts <- merge(samples, genus_counts)
genus_counts[, Barcode:=NULL]

genus_counts <- dt.to.matrix(genus_counts) 
genus_counts[is.na(genus_counts)] <- 0

# calculate Shannon index as alpha diversity
#shannon <- diversity(genus_counts, index = "shannon")
#shannon <- data.table(FID=names(shannon), Shannon=shannon)
#fwrite(shannon, "G_shannon.txt", sep="\t")

# calculate Bray-Curtis dissimilarities as beta distance
# transform reads count to log scale
genus_counts_log <- log(genus_counts + 1) # shift +1 for 0s
bc_log <- vegdist(genus_counts_log, upper=T, diag=T) # takes ~45 minutes
write.table(as.matrix(bc_log), "G_bray_log.tsv", quote=F, sep="\t")

# absolute reads count
bc <- vegdist(genus_counts, upper=T, diag=T) # takes ~45 minutes
write.table(as.matrix(bc), "G_bray.tsv", quote=F, sep="\t")