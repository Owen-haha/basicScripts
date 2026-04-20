suppressPackageStartupMessages(library(ape))
suppressPackageStartupMessages(library(data.table))

# take first column as the rownames
dt.to.matrix <- function(x) {
  x <- as.data.frame(x)
  x <- x[!is.na(x[, 1]), ]
  rownames(x) <- x[,1]
  x <- as.matrix(x[,-1])
  x
}

# plot file
pdf("genus_bray.pdf")

# bray, natural count
genus_bray <- fread("G_bray.tsv")
genus_bray <- dt.to.matrix(genus_bray)

pcoa_genus_bray <- pcoa(D = genus_bray)
pcoa_var <- apply(pcoa_genus_bray$vectors, 2, var)
pcoa_var_explained <- pcoa_var/sum(pcoa_var)
# output principle coordinates and pve 
write.table(pcoa_genus_bray$vectors, "genus_bray_pcoa.tsv", quote = F, sep = "\t")
write.table(pcoa_var_explained, "genus_bray_pcoa_pve.tsv", quote = F, sep = "\t", col.names = F)
# plot
pcoa_var <- apply(pcoa_genus_bray$vectors, 2, var)
pcoa_var_explained <- pcoa_var/sum(pcoa_var)
plot(pcoa_genus_bray$vectors[, 1], pcoa_genus_bray$vectors[, 2], pch=1, 
     xlab = paste0("Axis.1 ", format(pcoa_var_explained[1]*100, digits = 4), "%"), ylab = paste0("Axis.2 ", format(pcoa_var_explained[2]*100, digits = 4), "%"), main = "PCoA ordination\ngenus Bray distance")

par(mar=c(5.1,4.1,4.1,2.1))
plot(c(pcoa_var_explained[1:20], sum(pcoa_var_explained[1:20])), type='n', ylab = "Proportion (%)", xlab = "Principle component", main = "Top20 PCs\ngenus Bray distance")
lines(cumsum(pcoa_var_explained[1:20]), lty=1, col="red", type="o", pch=19)
lines(pcoa_var_explained[1:20], lty=1, col="blue", type = 'o', pch=19)
legend("topleft", legend = c("Proportion of variance", "Cumulative proportion"), col = c("blue", "red"), pch = 19)

dev.off()

