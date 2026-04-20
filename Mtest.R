#setwd("~/Google Drive File Stream/My Drive/Finrisk02/DataProcess/Genotype/Microbiome/Mtest/")
suppressPackageStartupMessages(library(corrplot))

#pdf("correlationPlot.pdf")

# Phylum
phylum <- read.table("common_phylum_clr_pearsonCC.tsv")
colnames(phylum) <- 1:ncol(phylum)
rownames(phylum) <- 1:nrow(phylum)
png("phylum.png", width=5.00, height=5.00, units='in', res=300)
#par(mar = c(1,5,10,1))
corrplot(as.matrix(phylum), order = "hclust", tl.col = "black", tl.srt = 45, tl.cex = 0.8, title = "Phylum",
         addCoef.col = "black", # Add coefficient of correlation
         diag=T, method="circle", #col=col(10), 
         number.cex = 0.5, number.digits = 1#, addrect = 3, rect.col = "red" #type = "upper",
         , mar = c(0, 0, 1, 0)
)
dev.off()

# Genus
png("genus.png", width=5.00, height=5.00, units='in', res=300)
genus <- read.table("common_genus_clr_pearsonCC.tsv")
colnames(genus) <- 1:ncol(genus)
rownames(genus) <- 1:nrow(genus)
corrplot(as.matrix(genus), order = "hclust", diag=T, tl.cex=0.4, tl.col="gray", title = "Genus", mar = c(0, 0, 1, 0))
dev.off()

# Species
png("species.png", width=5.00, height=5.00, units='in', res=300)
species <- read.table("common_species_clr_pearsonCC.tsv")
colnames(species) <- 1:ncol(species)
rownames(species) <- 1:nrow(species)
corrplot(as.matrix(species), order = "hclust", diag=T, tl.cex=0.4, tl.col="gray", title = "Species", mar = c(0, 0, 1, 0))
dev.off()

# Strain
png("strain.png", width=5.00, height=5.00, units='in', res=300)
strain <- read.table("common_strain_clr_pearsonCC.tsv")
colnames(strain) <- 1:ncol(strain)
rownames(strain) <- 1:nrow(strain)
corrplot(as.matrix(strain), order = "hclust", diag=T, tl.cex=0.4, tl.col="gray", title = "Strain", mar = c(0, 0, 1, 0))
dev.off()

## plot egein values
evals <- list(phylum = eigen(phylum, symmetric = T)$values,
                    genus = eigen(genus, symmetric = T)$values,
                    species = eigen(species, symmetric = T)$values,
                    strain = eigen(strain, symmetric = T)$values
                    )

pdf("eigenvalues.pdf")
par(mar = c(5.1,5.1,5.1,1.1))
# phylum
plot(evals$phylum, xlab = "Rank", ylab = "Eigenvalue", main = "Phylum", cex.lab=1.4)
abline(h = 1, lty = 2, col = "red")
plot(cumsum(evals$phylum), xlab = "Rank", ylab = "Accumulated eigenvalue", main = "Phylum", cex.lab = 1.4)
p90 <- length(evals$phylum) - sum(cumsum(evals$phylum)/sum(evals$phylum)>0.90)
abline(v = p90, lty = 2, col = "red")
# genus
plot(evals$genus, xlab = "Rank", ylab = "Eigenvalue", main = "Genus", cex.lab=1.4)
abline(h = 1, lty = 2, col = "red")
plot(cumsum(evals$genus), xlab = "Rank", ylab = "Accumulated eigenvalue", main = "Genus", cex.lab = 1.4)
p90 <- length(evals$genus) - sum(cumsum(evals$genus)/sum(evals$genus)>0.90)
abline(v = p90, lty = 2, col = "red")
# species
plot(evals$species, xlab = "Rank", ylab = "Eigenvalue", main = "Species", cex.lab=1.4)
abline(h = 1, lty = 2, col = "red")
plot(cumsum(evals$species), xlab = "Rank", ylab = "Accumulated eigenvalue", main = "Species", cex.lab = 1.4)
p90 <- length(evals$species) - sum(cumsum(evals$species)/sum(evals$species)>0.90)
abline(v = p90, lty = 2, col = "red")
# strain
plot(evals$strain, xlab = "Rank", ylab = "Eigenvalue", main = "Strain", cex.lab=1.4)
abline(h = 1, lty = 2, col = "red")
plot(cumsum(evals$strain), xlab = "Rank", ylab = "Accumulated eigenvalue", main = "Strain", cex.lab = 1.4)
p90 <- length(evals$strain) - sum(cumsum(evals$strain)/sum(evals$strain)>0.90)
abline(v = p90, lty = 2, col = "red")

dev.off()


p80 <- length(evals$phylum) - sum(cumsum(evals$phylum)/sum(evals$phylum)>0.8)
p85 <- length(evals$phylum)- sum(cumsum(evals$phylum)/sum(evals$phylum)>0.85)

p95 <- length(evals$phylum) - sum(cumsum(evals$phylum)/sum(evals$phylum)>0.95)

legend("center", legend = c(paste0("80%: ", p80), paste0("85%: ", p85), paste0("90%: ", p90), paste0("95%: ", p95)), 
       title = "Variance explained", bty='n', cex=1.2)
       