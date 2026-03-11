core_data_ls <- 
	list(
		tar_target(param_file, "target_params.json", format = "file"),
		tar_target(param_ls, jsonlite::read_json(param_file, simplifyVector = TRUE)),
		tar_target(ensgid_tb, prepare_ensembl_ids(x = c(param_ls$focus_targets))),
		tar_target(xena_cptac_pheno, get_xena_cptac_pheno()),
		tar_target(cbioportal_cptac_pheno, get_cbioportal_cptac_pheno()),
		tar_target(xena_cptac_scna, get_xena_cptac_scna(ensembl_id = ensgid_tb)),
		tar_target(xena_cptac_mrna, get_xena_cptac_mrna(ensembl_id = ensgid_tb))
	)
	
cptac_copynumber_blk <- 
	list(
		tar_target(cptac_ibaq, get_cptac_ibaq(ensembl_id = ensgid_tb)),
		tar_target(cptac_ibaq_density, plot_cptac_ibaq_density(x = cptac_ibaq, gene_filter = param_ls$focus_targets)),
		tar_target(name = cptac_ibaq_density_svg, command = write_svg(x = cptac_ibaq_density, file_out = "../../output/cptac_ibaq_density.svg"), format = "file"),
		tar_target(cptac_ibaq_density_m, plot_cptac_ibaq_mirror(x = cptac_ibaq,  gene_filter = param_ls$focus_targets)),
		tar_target(name = cptac_ibaq_density__m_svg, command = write_svg(x = cptac_ibaq_density_m, file_out = "../../output/cptac_ibaq_tumor_normal_density.svg"), format = "file"),
		tar_target(cptac_ibaq_wilcoxon, plot_cptac_ibaq_wilcoxon(x = cptac_ibaq, gene_filter = param_ls$focus_targets)),
		tar_target(cpatc_coexpression_coad, plot_coexpression(x = cptac_ibaq, indication = "coad")),
		tar_target(name = cpatc_coexpression_coad_svg, command = write_svg(x = cpatc_coexpression_coad, file_out = "../../output/cpatc_coexpression_coad.svg"), format = "file"),		
		# Specific report for this output
		tar_target(report_proteomics_cptac_t, class(cptac_ibaq_density_m)[1] == "tibble"),		
	    tarchetypes::tar_quarto(
			report_proteomics_cptac,
			path = "report_proteomics_cptac.qmd",
			quiet = TRUE,
			execute_params = list(dummy_param = report_proteomics_cptac_t)
		)		
	)
		
cptac_ibaq_blk <- 
	list(
		tar_target(cptac_ibaq_raw, get_cptac_ibaq_raw(ensembl_id = ensgid_tb))
	)
	
cptac_deg_blk <- 
	list(
		tar_target(cptac_deg, get_cptac_deg(ensembl_id = ensgid_tb)),
		tar_target(cptac_volcano, plot_volcano(x = cptac_deg, y = cptac_ibaq, gene_filter = param_ls$focus_targets))
	)	