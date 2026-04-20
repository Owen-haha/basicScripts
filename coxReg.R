library(data.table)
library(survival)
# convert data table to matrix, assumes first column is the rownames
dt.to.matrix <- function(dt) {
  df <- as.data.frame(dt)
  rownames(df) <- df[,1]
  mat <- as.matrix(df[,-1])
  mat
}

############## input files ###################
# loading phenotype table
FR02 <- fread("/csc/fr_metagenome/pheno/2015_60_Salomaa_Jain_dataFR02_FU16_2018-11-16_withtempadd_2019-07-08.txt")

# reading incident disease variable
ids <- fread("FR02_variable_INCIDENT.txt", head=T)
# taxa abundanc
abd_genus <- fread("/csc/fr_metagenome/inouye_fr2_2016/Owen/7Kgwas/stool_microbiome/GTDB_r89_adjBatch/data/all_stool_data/G_clr_abd.txt")
abd_species <- fread("/csc/fr_metagenome/inouye_fr2_2016/Owen/7Kgwas/stool_microbiome/GTDB_r89_adjBatch/data/all_stool_data/S_clr_abd.txt")
# mr results
mr <- fread("mr_taxa2disease.txt")
############## input files ###################

# remove individuals with extreme phenotype
# remove body height <1.47; clinical definition of dwarfism is aldult height < 1.47m, The average adult height among people with dwarfism is 1.22m.
FR02 <- FR02[!(PITUUS < 1.47)]  
# remove individual with BMI > 50
FR02 <- FR02[!(BMI > 50)]
# remove pregnant women
FR02 <- FR02[!(GRAVID == 2 & MEN==0)]

# keep samples matched data
FR02 <- FR02[Barcode %in% colnames(abd_genus)]

# get disease count
dat <- subset(FR02, select=colnames(FR02) %in% ids$NAME)
dat_colS <- colSums(dat, na.rm=T)    
dat_colS <- data.table(NAME=names(dat_colS), INCIDENT_COUNT=dat_colS)
ids <- merge(ids, dat_colS, by="NAME")
# write number of disease count: prevalence + incident
fwrite(ids, "FR02_disease_count.txt", sep="\t") 
# get AGEDIFF info
dat_agediff <- subset(FR02, select=colnames(FR02)%in% paste(ids$KEY, "_AGEDIFF", sep="") ) 
# merge into a table
dat <- cbind(FR02[, .(Barcode, BL_AGE, MEN, BMI)], dat)
dat <- cbind(dat, dat_agediff)
fwrite(dat, "disease_incdent_table.tsv", sep="\t")

# extract interested taxa
genus_sig <- abd_genus[Taxon %in% mr$exposure, ]
species_sig <- abd_species[Taxon %in% mr$exposure, ]
abd_sig <- rbind(genus_sig, species_sig)
# convert to matrix
abd_sig <- dt.to.matrix(abd_sig)

# coxregression loop: first loop is features and second loop is diseases 
for(i in 1:nrow(abd_sig)){
	cat("Proessing", i, "of", nrow(abd_sig), "taxa ....\n", sep=" ")
	tt <- data.table(Barcode=colnames(abd_sig), abd=abd_sig[i, ])
	tt[, abd:=scale(abd)] # standardized
	# initiate results matrix 
	res <- matrix(0, nrow=nrow(ids), ncol=5)
	for(j in 1:nrow(ids)){
		col_name <- c(paste("INCIDENT_", ids[j, KEY], sep=""), paste(ids[j, KEY], "_AGEDIFF", sep=""))
		phe <- subset(dat, select=colnames(dat) %in% c("Barcode", col_name))
		colnames(phe) <- c("Barcode", "event", "time")
		phe <- phe[!is.na(event) & time>0, ] # keep incident disease only
		# merge in a table and  make sure use the overlapped samples
		cox_dat <- tt[Barcode %in% phe$Barcode, ]
		cox_dat <- cox_dat[phe[Barcode %in% cox_dat$Barcode], on=.(Barcode)]
		cox_dat <- cox_dat[dat[Barcode %in% cox_dat$Barcode, .(Barcode, BL_AGE, MEN, BMI)], on=.(Barcode)] # add covariates 
		# skip if no incident event
		if(sum(cox_dat$event)==0){ 
			res[j, ] <- NA
			next
		}
		res_surv <- Surv(time = cox_dat$time, event = cox_dat$event)
		res_cox <- summary(coxph(res_surv ~ abd + BL_AGE + strata(as.factor(MEN)) + log(BMI), data=cox_dat)) # adjust for age + sex + bmi
		res[j, ] <- c(format(res_cox$nevent, digits=0), res_cox$conf.int["abd", -2], res_cox$coefficients["abd", 5])
	}
	colnames(res) <- c("nevent", colnames(res_cox$conf.int)[-2], "pvalue")
	res <- as.data.table(res)
	res$Disease <- ids$KEY
	res$LongName <- ids$LONGNAME
	# ouput results
	fwrite(res[, c(6:7, 1:5)], paste0(rownames(abd_sig)[i], "_coxReg.txt"), sep = "\t", na = "NA", quote=F)
}
