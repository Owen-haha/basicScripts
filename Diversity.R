library(data.table)
library(vegan)
library(ape)
library(phyloseq)

dt.to.matrix <- function(x){
	n <- x[, 1]
	x <- as.matrix(x[, -1])
	rownames(x) <- n
	return(x)
}

#sample_info <- fread("../yCRC_n460_info_20230302.tsv")
sample_info <- fread("../yCRC_n460_info_20230307.tsv")
prof <- read.table("species_mp3.tsv", head=T)
# datatable to matrix
prof<- dt.to.matrix(prof)
prof <- prof[, colnames(prof) %in% sample_info$Stool_CNGB_ID]
#prof <- as.matrix(prof)

# remove taxa did not present in any sample
#prof <- prof[rowSums(prof)>0, ]

# alpha diversity
shannon <- diversity(t(prof), index="shannon")
shannon <- data.table(sampleID=names(shannon), Shannon=shannon, Number_of_species=colSums(prof>0))
fwrite(shannon, file="species_shannon.tsv", sep="\t", quote=F)

# chao1, observed species
s <- estimate_richness(otu_table(ceiling(prof), taxa_are_rows = TRUE), measures = c("Observed", "Chao1", "Shannon"))

# beta diversity, Bray-curtis distance
bcDist <- vegdist(t(prof), upper=T, diag=T)
write.table(as.matrix(bcDist), file="species_bcDist.tsv", quote=F)

# hierachical clustering
plot(hclust(bcDist))

# PCoA
pcoa_bc <- pcoa(D = bcDist)
pcoa_var <- apply(pcoa_bc$vectors, 2, var)
pcoa_var_explained <- pcoa_var/sum(pcoa_var)

pcoa_bc_forPlot <- data.table(SampleID=rownames(pcoa_bc$vectors), PC1=pcoa_bc$vectors[, 1], PC2=pcoa_bc$vectors[, 2])
fwrite(pcoa_bc_forPlot, file="species_bcDist_pcoa_forPlot.tsv", sep="\t", quote=F)
fwrite(as.data.frame(pcoa_var_explained), file="species_bcDist_pcoa_varExplained.tsv", row.names=T, sep="\t", quote=F)

plot(pcoa_bc$vectors[, 1], pcoa_bc$vectors[, 2], pch=1, 
     xlab = paste0("PC1 (", format(pcoa_var_explained[1]*100, digits = 4), "%)"), 
     ylab = paste0("PC2 (", format(pcoa_var_explained[2]*100, digits = 4), "%)"), 
     main = "PCoA ordination\nBray-curtis distance")

dev.off()
