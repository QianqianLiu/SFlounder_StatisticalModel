***** Note ******
The setwd() command at the beginning of each Rscript should be customized.

***** folder structure *****
|- 01JAI_s_t.R: this reads raw SAS data, and produces yearly data with temperature and salinity. (JAI_mayjune_temp_sal_pam_yr.csv)
|- 02gsi_msl_rd_wind.R: produces other yearly environmental data
|- 03produce_data_for_analysis.R: produces the final data frame for analysis.
|- 04produce_candidate_features.R: use regsubsets() to produce 19 candidate features to be processed in GAM.
|- 05gam.R: Use GAM to further narrow down to 10 features. Produce results such as sensitivity analysis and testing MSE. Plot.
|- readme.txt: this file.
|- data
	|- raw
		|- southern_flounder_120_all_juv.sas7bdat: main raw data. used by 01
		|- AppendixB2b.txt: coordinates. required by 01
		|- Chen_EN4_T200_GSI_1954_2023_monthly.xlsx. GSI data. used by 02
		|- Beaufort_original_water_level.csv. used by 02
		|- riv_monthly.txt. required by 02
		|- RoanokeRiver_at_RoanokeRapids_monthly.txt. used by 02
		|- wind_monthly_8sectors_1979to2022_v2.txt. used by 02
	|- processed
		|- JAI_mayjune_temp_sal_pam_yr.csv: produced by 01. used by 03
		|- gsi_yr.csv: produced by 02. used by 03
		|- beaufort_msl_yr.csv: produced by 02. used by 03
		|- tar_neuse_yr.csv: produced by 02. ******************* not used in analysis ******
		|- roanoke_yr.csv: produced by 02. used by 03
		|- wind8_bi_yr.csv: produced by 02. used by 03
		|- dataframe_for_analysis.csv: produced by 03. used by 04, 05
|- results
	|- top_correlation.txt: file to record correlations with JAI. produced by 04.
	|- candidate_features.txt: record candidate features determined by regsubsets(). produced by 04. used by 05
	|- gam_full_table.csv: full gam model (10 features) table. produced by 05
	|- sensitivity_table.csv. produced by 05
	|- gam_mse.jpg: produced by 05







