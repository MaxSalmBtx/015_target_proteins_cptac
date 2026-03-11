## @knitr fonts
## Fonts
## https://fonts.google.com/
library(sysfonts)
# sysfonts::font_families_google(db_cache = TRUE, handle = curl::new_handle()) # all options
sysfonts::font_add_google("Lato", "lato")
sysfonts::font_add_google("Open Sans", "opensans")
# sysfonts::font_add_google("Raleway", "raleway")
# sysfonts::font_add_google("Fira Sans", "firasans")
showtext::showtext_auto()

## Plotting themes
library(ggplot2)
old_theme <- 
  ggplot2::theme_set(ggplot2::theme_minimal()) +
  ggplot2::theme_update(
    legend.title = element_blank(),
    # legend.justification = c(0, 1), 
    # legend.position = c(.1, 1.075),
    legend.background = element_blank(),
    axis.title= element_text(family = "opensans", size = 10),
    plot.title = element_text(family = "lato", size = 20, margin = margin(b = 10)),
    plot.subtitle = element_text(family = "opensans", size = 10, color = "darkslategrey", margin = margin(b = 25)),
    plot.caption = element_text(family = "opensans", size = 8, margin = margin(t = 10), color = "grey70", hjust = 0)
  )
## ---- end



## Helper functions

get_btx_palette <- function() {
	BTX_COL <-
		list(
			blue_d_in = c(189, 197, 255),
			blue_d_out = c(0, 62, 193),
			blue_l_in = c(179, 223, 255),
			blue_l_out = c(0, 151, 229),
			green_in = c(195, 249, 195),
			green_out = c(0, 169, 0),
			pink_in = c(254, 195, 252),
			pink_out = c(184, 56, 180),
			purple_in = c(212, 178, 255),
			purple_out = c(151, 73, 254),
			gray_in = c(214, 214, 214),
			gray_out = c(0, 0, 0)	
		)
	tmp <- rep(NA, length(BTX_COL))	
	for (i in 1:length(BTX_COL)) {
	  tmp[i] <- 
		rgb(
			red = (BTX_COL[[i]][1]), 
			green = (BTX_COL[[i]][2]), 
			blue = (BTX_COL[[i]][3]),
			maxColorValue = 255
		)
	}
	names(tmp) <- names(BTX_COL)
	BTX_COL <- as.list(tmp)	
	return(BTX_COL)

}

get_palette <- function(annot, max_val = NULL) {
	#paletteer::palettes_d_names |> dplyr::filter(length == length(phase_cols) & type == "sequential") |> View()

	## Target Type --------------------------------------------------------
	BTX_COL <- get_btx_palette()
	color_type <-
		c(
			"amplicon" = BTX_COL$green_out,             
			"portfolio" = BTX_COL$blue_d_in,             
			"positive_control_adc" = BTX_COL$blue_d_out, 
			"positive_control_radio" = BTX_COL$blue_l_out,
			"additional_targets" = BTX_COL$pink_out 
		)
	## Target Phase -------------------------------------------------------
	color_phase <- levels(annot$`Highest Phase of Development`)
	color_phase <- paletteer::paletteer_d("MoMAColors::Ernst", n = length(color_phase))
	names(color_phase) <- levels(annot$`Highest Phase of Development`)
	## Target Level -------------------------------------------------------
	if (!is.null(max_val)) {
		hokusai_heatmap <- as.character(paletteer::paletteer_d("MetBrewer::Hokusai3"))		
		breaks <- seq(0, round(max_val), length.out = length(hokusai_heatmap))
		hokusai_heatmap <- circlize::colorRamp2(breaks = breaks, colors = hokusai_heatmap)		
		
		tealrose_heatmap <- as.character(paletteer::paletteer_c(palette = "grDevices::TealRose", direction = -1, n = 300))
		breaks_1 <- seq(0, round(max_val), length.out = length(tealrose_heatmap))
		tealrose_heatmap <- circlize::colorRamp2(breaks = breaks_1, colors = tealrose_heatmap)

		# grDevices::Blues 3
		# grDevices::Purples 2
		# grDevices::Purple-Blue
		purple_heatmap <- as.character(paletteer::paletteer_c(palette = "grDevices::Purples 3", direction = -1, n = 300))		
		breaks <- seq(0, round(max_val), length.out = length(purple_heatmap))
		purple_heatmap <- circlize::colorRamp2(breaks = breaks, colors = purple_heatmap)				
	}else{
		hokusai_heatmap = NULL
		tealrose_heatmap = NULL
		purple_heatmap = NULL
	}
	## Amplicon incidence
	amp_cols <-	circlize::colorRamp2(breaks = c(0, 100), colors = c(BTX_COL$gray_in, BTX_COL$gray_out))

	return(list(color_type = color_type, color_phase = color_phase, hokusai_heatmap = hokusai_heatmap, tealrose_heatmap = tealrose_heatmap, purple_heatmap = purple_heatmap, amp_cols = amp_cols))	
}


add_btx_logo <- function(p, l = "./IMG/2k B.png") {
	p <-
		stylehaven::add_logo(
			p, 
			image = l, 
			position = "right", 
			height = 0.025
		)
	p
	# Add horizontal line on top
	# It goes from x = 0 (left) to x = 1 (right) on the very top of the chart (y = 1)
	# You can think of 'gp' and 'gpar' as 'graphical parameters'.
	# There we indicate the line color and width
	# grid.lines(
	  # x = c(0, 1),
	  # y = 1,
	  # gp = gpar(col = BTX_COL$blue_d_out, lwd = 4)
	# )

	# # Add rectangle on top-left
	# # lwd = 0 means the rectangle does not have an outer line
	# # 'just' gives the horizontal and vertical justification
	# grid.rect(
	  # x = 0,
	  # y = 1,
	  # width = 0.05,
	  # height = 0.01,
	  # just = c("left", "top"),
	  # gp = gpar(fill = BTX_COL$blue_d_out, lwd = 0)
	# )
	
}
## ---- end

	
write_heatmap <- function(x, file_out) {
	svglite::svglite(file_out, width = 32.47, height = 13.1)
	ComplexHeatmap::draw(
		x, 
		heatmap_legend_side = "top", 
		annotation_legend_side = "top"
	)
	invisible(dev.off())
	return(file_out)
}

write_svg <- function(x, file_out, w = 32.47, h = 13.1) {
	svglite::svglite(file_out, width = w, height = h)
	# add_btx_logo(x) # need to update to import as SVG and add?
	if(any(class(x) %in% "ggmatrix")) {
		print(x)
	}else{
		plot(x)
	}
	invisible(dev.off())
	return(file_out)
}


prepare_ensembl_ids <- function(x) {

	# Convert from gene.symbol to ensembl.gene
	library(EnsDb.Hsapiens.v86)
	output <- 
		ensembldb::select(
			EnsDb.Hsapiens.v86, 
			keys = x, 
			keytype = "SYMBOL", 
			columns = columns(EnsDb.Hsapiens.v86)
		) |>
		dplyr::filter(grepl("ENSG", GENEID)) |>
		dplyr::filter(TXBIOTYPE == "protein_coding") |>
		dplyr::select(GENEID, SYMBOL, UNIPROTID) |>
		dplyr::distinct()

	# Test outupt
	if(all(x %in% output$SYMBOL)) {
		return(output)
	}else{
		logger::log_warn("Missing ensembl ID.")
		return(output)
	}
}	


## Load phenotype data from Xena

get_xena_cptac_pheno <- function() {

	# Warning: this appears to be using a different set of identifiers to the rest of the original data! Fixed by using cbioportal for metadata

	clinical_data <-
		UCSCXenaTools::XenaData |>
		dplyr::filter(XenaHostNames == "gdcHub") |>
		dplyr::filter(DataSubtype == "phenotype") |>  # select clinical dataset
		dplyr::filter(XenaDatasets == "CPTAC-3.clinical.tsv") |>  # select dataset
		UCSCXenaTools::XenaGenerate() |>  # generate a XenaHub object
		UCSCXenaTools::XenaQuery() |>
		UCSCXenaTools::XenaDownload()
	clinical_data <- 
		UCSCXenaTools::XenaPrepare(clinical_data) |>
		janitor::clean_names() 
	return(clinical_data)
}


get_cbioportal_cptac_pheno <- function() {

	# --- Out of date, only 53 studies
	# library(cbioportalR)
	# cbioportalR::set_cbioportal_db(db = "public")
	# cbioportalR::test_cbioportal_db()

	# cbioportalR::available_studies() |> View() # TCGA/HTAN only?
	# available_clinical_attributes(study_id = "acc_tcga") 

	# get_clinical_by_study("acc_tcga")
 
	# --- Useful for specific SYMBOL molecular queries, unclear where clinical info lives
	# library(cBioPortalData) # MultiAssayExperiment objects
	# library(AnVIL)
	# cbio <- cBioPortal()
	
	studies <- getStudies(cbio, buildReport = TRUE) # 527 studies
	study_tb <- 
		studies |>
		dplyr::filter(grepl("cptac", studyId))

	clinical_ls <- vector("list", nrow(study_tb))
	names(clinical_ls) <- study_tb$studyId
	for(n in names(clinical_ls)) {
		clinical_ls[[n]] <- 
			cBioPortalData::clinicalData(cbio, studyId = n)	# "brca_cptac_2020" for ER+ status
	}

	return(clinical_ls)	
}


## Load SCNA data from Xena
get_xena_cptac_scna <- function(ensembl_id) {
	# tar_load(ensgid_tb); ensembl_id = ensgid_tb
	HOST <- "https://gdc.xenahubs.net"
	## Gene expression data
	dataset <- "CPTAC-3.gene-level_ascat-ngs.tsv"
	library(UCSCXenaTools)
	all_gene_identifiers <- .p_dataset_field(HOST, dataset) 
	ensembl_id_toil <-
		grep(paste(unique(ensembl_id$GENEID), collapse = "|"), all_gene_identifiers, value = TRUE)
	scna <-
		UCSCXenaTools::fetch_dense_values(
		  host = HOST,
		  dataset = dataset,
		  identifiers = ensembl_id_toil, 
		  use_probeMap = FALSE # change if using HUGO
		)
	# Transpose each fetched matrix so that samples are rows and genes are columns
	# This makes the data more commonly structured for downstream analysis.	
	scna <- t(scna) 
	# Simplify column names
	colnames(scna) <- 
		tools::file_path_sans_ext(colnames(scna))
	# Clean
	scna <- 
		scna |>
			as.data.frame() |>
			tibble::rownames_to_column(var = "sample")
	# Return fetched gene data
	return(scna)


}


## Load mRNA data from Xena
get_xena_cptac_mrna <- function(ensembl_id) {

	# tar_load(ensgid_tb); ensembl_id = ensgid_tb

	HOST <- "https://gdc.xenahubs.net"
	## Gene expression data
	dataset <- "CPTAC-3.star_tpm.tsv" 
	library(UCSCXenaTools)
	all_gene_identifiers <- .p_dataset_field(HOST, dataset) 
	ensembl_id_toil <-
		grep(paste(unique(ensembl_id$GENEID), collapse = "|"), all_gene_identifiers, value = TRUE)
	transcriptome <-
		UCSCXenaTools::fetch_dense_values(
		  host = HOST,
		  dataset = dataset,
		  identifiers = ensembl_id_toil, 
		  use_probeMap = FALSE # change if using HUGO
		)
	# Transpose each fetched matrix so that samples are rows and genes are columns
	# This makes the data more commonly structured for downstream analysis.	
	transcriptome <- t(transcriptome) 
	# Simplify column names
	colnames(transcriptome) <- 
		tools::file_path_sans_ext(colnames(transcriptome))
	# Clean
	transcriptome <- 
		transcriptome |>
			as.data.frame() |>
			tibble::rownames_to_column(var = "sample")
	# Return fetched gene expression data
	return(transcriptome)
}

## Load iBAQ (raw) from paper
get_cptac_ibaq_raw <- function(ensembl_id) {

	# Pan-cancer Proteomics Analysis to Identify Tumor-Enriched and Highly Expressed Cell Surface Antigens as Potential Targets for Cancer Therapeutics https://zenodo.org/records/7991979

	fof <- 
		list.files(
			path = "../../../003_target_metric_emd/input/cptac/CPTAC-PAN-cancer/iBAQ",
			pattern = ".RData",
			full.names = TRUE
		)
	ibaq <- 
		miceadds::load.Rdata2(filename = fof[1]) |>
		tibble::rownames_to_column(var = "SYMBOL") |>
		tidyr::pivot_longer(!SYMBOL, names_to = "Tumor", values_to = "ibaq")

	meta <- 
		miceadds::load.Rdata2(filename = fof[2]) |>
		tibble::rownames_to_column(var = "Tumor")

	baq_tb <- 
		ibaq |>
		dplyr::left_join(meta, by = "Tumor") |>
		dplyr::filter(SYMBOL %in% ensembl_id$SYMBOL) # this ibaq column is also in the coynumber file; what differs is the metadata, that flags the normal samples
		
	return(baq_tb)

}

## Load iBAQ (copynumber) from paper
get_cptac_ibaq <- function(ensembl_id = ensgid_tb) {

	# Pan-cancer Proteomics Analysis to Identify Tumor-Enriched and Highly Expressed Cell Surface Antigens as Potential Targets for Cancer Therapeutics https://zenodo.org/records/7991979

	fof <- 
		list.files(
			path = "../../../003_target_metric_emd/input/cptac/CPTAC-PAN-cancer/Copy number",
			pattern = ".RData",
			full.names = TRUE
		)
	lambda <- function(f) {
		tmp <- 
			miceadds::load.Rdata2(filename = f) |>
			tibble::as_tibble() |>
			dplyr::rename("copy_number" = contains("ibaq_copy_number"))
		return(tmp)
	}
	baq_ls <- lapply(X = fof, FUN = lambda)
	names(baq_ls) <- 
		stringr::str_replace(basename(fof), "^[a-z]+_([a-z]+)_.*$", "\\1")
	baq_tb <-
		baq_ls |>
		dplyr::bind_rows(.id = "Cancer") |>
		dplyr::rename("SYMBOL" = "Gene") |>
		dplyr::filter(SYMBOL %in% ensembl_id$SYMBOL) 

	# Add metadata
	fof <- "../../../003_target_metric_emd/input/cptac/CPTAC-PAN-cancer/iBAQ/CPTAC_PAN_T_N_iBAQ_pheno.RData"
	meta <- 
		miceadds::load.Rdata2(filename = fof) |>
		tibble::rownames_to_column(var = "Tumor") |>
		dplyr::mutate(ind = tolower(ind)) |>
		dplyr::rename("Cancer" = "ind") |>
		dplyr::select(!sample)

	out_tb <- 
		baq_tb |>
		dplyr::left_join(meta, by = c("Cancer", "Tumor"))

	return(out_tb)

}


## Load DEG from paper
get_cptac_deg <- function(ensembl_id = ensgid_tb) {

	# Pan-cancer Proteomics Analysis to Identify Tumor-Enriched and Highly Expressed Cell Surface Antigens as Potential Targets for Cancer Therapeutics https://zenodo.org/records/7991979

	fof <- 
		list.files(
			path = "../../../003_target_metric_emd/input/cptac/CPTAC-PAN-cancer/DEG",
			pattern = ".csv",
			full.names = TRUE
		)
	lambda <- function(f) {
		return(readr::read_csv(f))
	}
	deg_ls <- lapply(X = fof, FUN = lambda)	
	names(deg_ls) <- 
		stringr::str_replace(basename(fof), "^[a-z]+_([a-z]+)_.*$", "\\1")
	deg_tb <-
		deg_ls |>
		dplyr::bind_rows(.id = "Cancer") |>
		dplyr::rename("SYMBOL" = "ID") |>
		dplyr::filter(SYMBOL %in% ensembl_id$SYMBOL) 

	return(deg_tb)

}

## Plot mirrored density plots for iBAQ/copynumber (tumour/normal)
plot_cptac_ibaq_mirror <- function(x, y, gene_filter) {

	# tar_load(cptac_ibaq); x = cptac_ibaq; gene_filter = c("DDR1", "ITGA3", "ST14", "NECTIN4", "ERBB2", "FOLH1", "CEACAM5")

	library(ggplot2)

	merged_tb <-
		x |>
		dplyr::filter(SYMBOL %in% gene_filter) |>
		tidyr::drop_na(copy_number) |>
		dplyr::mutate(log10cn = log10(`copy_number` + 1)) |>
		# dplyr::mutate(Tissue = ifelse(is.na(Tissue) & grepl("^T", Tumor), "Tumor", Tissue)) |>
		# dplyr::mutate(Tissue = ifelse(is.na(Tissue) & grepl("^N", Tumor), "Normal", Tissue)) |>
		dplyr::mutate(data_t = ifelse(Tissue == "Tumor", log10cn, NA)) |>
		dplyr::mutate(data_n = ifelse(Tissue == "Normal", log10cn, NA)) |>
		dplyr::mutate(
			Cancer = 
				dplyr::case_match(
					Cancer,
					"ucec" ~ "Endometrial Cancer",
					"lscc" ~ "Lung Squamous Cell Carcinoma",
					"luad" ~ "Lung Adenocarcinoma",
					"hnscc" ~ "Head and Neck Cancer",
					"ccrcc" ~ "Renal Cancer",
					"pda" ~ "Pancreatic Cancer",
					"coad" ~ "Colon Cancer",
					"ov" ~ "Ovarian Cancer",
					"gbm" ~ "Glioblastoma",
					"brca" ~ "Breast Cancer",
					.default = "Cancer"
				)
		) 

	tumour_tb <-
		merged_tb |>
		dplyr::filter(Tissue == "Tumor") |>
		tidyr::drop_na(data_t)
	normal_tb <-
		merged_tb |>
		dplyr::filter(Tissue == "Normal") |>
		tidyr::drop_na(data_n)
		
	msg <- glue::glue("Data: CPTAC, re-processed by Wang et al. Assumes a total protein count per cell of 2x10^9.")	
	a_density_plot <-
		merged_tb |>
		dplyr::select(Cancer, Tumor) |>
		ggplot() +
		geom_vline(xintercept = log10(c(30000, 60000)), lty = 2) +
		geom_density(data = tumour_tb, aes(x = data_t, y = ..density.., color = SYMBOL, fill = SYMBOL), linewidth = 1.5, alpha = 0.5) +
		geom_density(data = normal_tb , aes(x = data_n, y = -..density.., color = SYMBOL, fill = SYMBOL), linewidth = 1.5, alpha = 0.5) +
		facet_wrap(vars(Cancer), ncol = 3, scales = "free_y") +
		theme(
			legend.position = 'top',
			text=element_text(size = 20),
			plot.background = element_rect(color = NA, fill = "grey97")
		) +
		paletteer::scale_fill_paletteer_d("ggsci::default_nejm", direction = 1) +	
		paletteer::scale_color_paletteer_d("ggsci::default_nejm", direction = 1)	+
		labs(
			x = "Protein Abundance (log10(copies per cell))", 
			y = "Density",
			color = "Target",
			fill = "Target",
			caption = msg
		) 
		
	## QC: Sanity check
	# get_layer_data(plot = a_density_plot, i = 2L)

	return(a_density_plot)
	
}


## Plot volcano plots for DEGs
plot_volcano <- function(x, y, gene_filter) {

	# tar_load(cptac_deg); x = cptac_deg; tar_load(cptac_ibaq); y = cptac_ibaq; gene_filter = param_ls$focus_targets

	ibaq_median <-
		y |>
		dplyr::filter(Tissue == "Tumor") |>
		dplyr::group_by(Cancer, SYMBOL) |>
		tidyr::drop_na(ibaq) |>
		dplyr::summarise(med = median(copy_number, na.rm = TRUE))

	to_plot <-
		x |>
		dplyr::left_join(ibaq_median, by = c("Cancer", "SYMBOL")) |>
		dplyr::filter(SYMBOL %in% gene_filter) |>
		dplyr::mutate(log10p = -log10(adj.P.Val)) |>
		dplyr::mutate(Cancer = tolower(Cancer)) |>
		dplyr::mutate(
			Cancer = 
				dplyr::case_match(
					Cancer,
					"ucec" ~ "Endometrial",
					"lscc" ~ "Lung (Squamous)",
					"luad" ~ "Lung (Adenocarcinoma)",
					"hnscc" ~ "Head & Neck",
					"ccrcc" ~ "Renal",
					"pda" ~ "Pancreatic",
					"coad" ~ "Colon",
					"ov" ~ "Ovarian",
					"gbm" ~ "Glioblastoma",
					"brca" ~ "Breast",
					.default = "Cancer"
				)
		) |>
		dplyr::mutate(lbl = stringr::str_c(SYMBOL, Cancer, sep = "|")) 
		
	msg <- glue::glue("Data: CPTAC, re-processed by Wang et al.")	
	a_plt <- 
		to_plot |>
		ggplot(aes(x = logFC, y = log10p, label = lbl, color = SYMBOL, fill = SYMBOL, size = med)) +
		geom_point(shape = 21, alpha = 0.75) +
		ggrepel::geom_text_repel(size = 3.5, max.overlaps = 5) +
		theme(
			legend.position = 'top',
			text=element_text(size = 20),
			plot.background = element_rect(color = NA, fill = "grey97")
		) +
		paletteer::scale_fill_paletteer_d("ggsci::default_nejm", direction = 1) +	
		paletteer::scale_color_paletteer_d("ggsci::default_nejm", direction = 1) +
		labs(
			x = "Log Fold Change", 
			y = "-log10(adjusted p-value)",
			color = "Indication",
			fill = "Indication",
			size = "Protein abundance (median iBAQ)",
			caption = msg
		) 
	return(a_plt)
}


## Plot density plots for iBAQ copynumber
plot_cptac_ibaq_density <- function(x, gene_filter, is_density = TRUE) {

	# tar_load(cptac_ibaq); x = cptac_ibaq; gene_filter = c("DDR1", "ITGA3", "ST14", "NECTIN4", "ERBB2", "FOLH1", "SSTR2"); is_density = TRUE

	library(ggplot2)

	to_plot <- 
		x |>
		dplyr::filter(SYMBOL %in% gene_filter) |>
		dplyr::filter(grepl("^T", Tumor)) |> # Filter to tumour samples
		dplyr::mutate(log10cn = log10(`copy_number` + 1)) |>
		dplyr::mutate(
			Cancer = 
				dplyr::case_match(
					Cancer,
					"ucec" ~ "Endometrial Cancer",
					"lscc" ~ "Lung Squamous Cell Carcinoma",
					"luad" ~ "Lung Adenocarcinoma",
					"hnscc" ~ "Head and Neck Cancer",
					"ccrcc" ~ "Renal Cancer",
					"pda" ~ "Pancreatic Cancer",
					"coad" ~ "Colon Cancer",
					"ov" ~ "Ovarian Cancer",
					"gbm" ~ "Glioblastoma",
					"brca" ~ "Breast Cancer",
					.default = "Cancer"
				)
		) 
	msg <- glue::glue("Data: CPTAC, re-processed by Wang et al.")	
	if (is_density) {
		a_density_plot <-
			to_plot |>	
			ggplot(aes(x = log10cn, color = SYMBOL, fill = SYMBOL)) +
			geom_density(linewidth = 1.5, alpha = 0.5) +
			facet_wrap(vars(Cancer), ncol = 3, scales = "free_y") +
			theme(
				legend.position = 'top',
				text=element_text(size = 20),
				plot.background = element_rect(color = NA, fill = "grey97")
			) +
			paletteer::scale_fill_paletteer_d("ggsci::default_nejm", direction = 1) +	
			paletteer::scale_color_paletteer_d("ggsci::default_nejm", direction = 1)	+
			labs(
				x = "Protein Abundance (log10(copy number))", 
				y = "Density",
				color = "Target",
				fill = "Target",
				caption = msg
			) 	
	}else{
		a_density_plot <-
			to_plot |>	
			ggplot(aes(x = log10cn, y = Cancer, color = SYMBOL, fill = SYMBOL)) +
			geom_boxplot(alpha = 0.5) +
			#geom_jitter(size=0.4, alpha=0.9) +
			facet_wrap(vars(Cancer), ncol = 1, scales = "free_y") +
			theme(
				legend.position = 'top',
				text=element_text(size = 20),
				plot.background = element_rect(color = NA, fill = "grey97")
			) +
			paletteer::scale_fill_paletteer_d("ggsci::default_jco", direction = 1) +	
			paletteer::scale_color_paletteer_d("ggsci::default_jco", direction = 1)	+
			labs(
				x = "Protein Abundance (log10(copy number))", 
				y = "Density",
				color = "Target",
				fill = "Target",
				caption = msg
			) +
			theme(strip.text = element_blank())			
	}
	return(a_density_plot)
	

}

## Test rank differences between targets
plot_cptac_ibaq_wilcoxon <- function(x, gene_filter, is_density = TRUE) {

	# TODO: pairwise wilcoxon tests -> convert results to grouped matrix
	# Put in context of portfolio/competitors ()

	# tar_load(cptac_ibaq); x = cptac_ibaq; gene_filter = c("DDR1", "ITGA3", "ST14", "NECTIN4", "ERBB2", "FOLH1", "SSTR2")

	library(ggplot2)
	to_plot <- 
		x |>
		dplyr::filter(SYMBOL %in% gene_filter) |>
		dplyr::filter(grepl("^T", Tumor)) |> # Filter to tumour samples
		dplyr::mutate(log10cn = log10(`copy_number` + 1)) |>
		dplyr::mutate(
			Cancer = 
				dplyr::case_match(
					Cancer,
					"ucec" ~ "Endometrial Cancer",
					"lscc" ~ "Lung Squamous Cell Carcinoma",
					"luad" ~ "Lung Adenocarcinoma",
					"hnscc" ~ "Head and Neck Cancer",
					"ccrcc" ~ "Renal Cancer",
					"pda" ~ "Pancreatic Cancer",
					"coad" ~ "Colon Cancer",
					"ov" ~ "Ovarian Cancer",
					"gbm" ~ "Glioblastoma",
					"brca" ~ "Breast Cancer",
					.default = "Cancer"
				)
		) 

	wilcox <- 
		ggpubr::compare_means(
			log10cn ~ SYMBOL, 
			data = to_plot, 
			paired = FALSE, 
			method = "wilcox.test",
			p.adjust.method = "holm",
			#ref.group = ".all.", 
			group.by = "Cancer"
		)
	## Bubble plot
	## Loop through indications
	msg <- glue::glue("Data: CPTAC, re-processed by Wang et al.")	
	targs <- unique(wilcox$Cancer)
	a_plt_ls <- vector("list", length(targs))
	names(a_plt_ls) <- targs
	for(targ in targs) {
		a_plt_ls[[targ]] <-
			wilcox |>
			dplyr::filter(Cancer == targ) |>
			dplyr::filter(p.adj <= 0.05) |>
			ggplot2::ggplot(aes(x = group1, y = group2)) +
			geom_point(aes(size = -log10(p.adj), fill = -log10(p.adj), color = -log10(p.adj)), shape = 21, alpha = 0.75) +
			paletteer::scale_fill_paletteer_c(palette = "grDevices::TealRose", direction = -1) + 		
			paletteer::scale_color_paletteer_c(palette = "grDevices::TealRose", direction = -1) + 		
			theme_minimal() +
			theme(
				legend.position = 'top',
				text = element_text(color = 'grey40')
			) +
			theme(
				plot.background = element_rect(color = NA, fill = "grey97"),
				axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10),
				axis.text.y = element_text(size = 16)
			) +
			scale_size_area(
				limits = range(0, 80), 
				max_size = 15,
				breaks = seq(0, 80, 20),
				labels = seq(0, 80, 20),
				guide  = legendry::guide_circles(vjust = 0.5, hjust = 0, text_position = "bottom")
			) +
			labs(
				title = glue::glue("{targ}"),
				x = element_blank(), 
				y = element_blank(), 
				fill = 'Wilcoxon Rank Sum Test (-log10(adjusted p-value))',
				size = "-log10(adjusted p-value)",
				caption = msg
			) +
			guides(
				col = guide_none(),
				size = guide_none(),
				fill = guide_colorbar(
				  barheight = unit(0.5, 'cm'),
				  barwidth = unit(10, 'cm'),
				  title.position = 'top'
				)
			) 
		write_svg(
			x = a_plt_ls[[targ]], 
			file_out = glue::glue("../../output/cptac_wilcox_{targ}.svg"), 
			w = 13.1, 
			h = 13.1
		)	
	}

	return(a_plt_ls)


}

## Coexpression 

plot_coexpression <- function(x, indication) {

	# tar_load(cptac_ibaq); x = cptac_ibaq; indication = "coad"

	library(ggplot2)

	to_plot <- 
		x |>
		dplyr::filter(Tissue %in% "Tumor") |>
		dplyr::filter(Cancer == indication) |> 
		dplyr::select(Tumor, SYMBOL, copy_number) |>
		dplyr::group_by(Tumor) |> 
		tidyr::pivot_wider(names_from = SYMBOL, values_from = copy_number) |>
		dplyr::ungroup() |>
		dplyr::select(!Tumor)
		
	a_plot <- 	
		GGally::ggpairs(to_plot, aes(alpha = 0.75))	
		
	return(a_plot)
}

