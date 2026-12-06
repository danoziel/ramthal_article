



stack_dfs <- function(lst) {
  imap(lst, \(d, nm) {
    d <- mutate(d, across(everything(), as.character))
    bind_rows(
      tibble(!!!set_names(c(nm, rep("", ncol(d) - 1)), paste0("V", seq_len(ncol(d))))),
      set_names(rbind(names(d), as.matrix(d)) |> as_tibble(.name_repair = "minimal"), paste0("V", seq_len(ncol(d)))),
      tibble(!!!set_names(rep("", ncol(d)), paste0("V", seq_len(ncol(d)))))
    )
  }) |> bind_rows()
}

results_summary_1 <- c(df_summaries, drip_water_source_DFs)
results_summary_2 <- list("Crop Summary" = crop_summary_Paper, 
                          "BALANCE TESTS" = t_test_table)
results_impact_reg_1 <- lst(table_agri, table_economic, table_assets , table_social)
results_impact_reg_2 <- lst(table_drip_17_22, table_drip_land_and_water_source)

results_summary_3 <- c(lst("COST-BENEFIT ANALYSIS"=cba_transposed_summary),
                       list(title <- data.frame(O = "SECTION: SOCIOECONOMIC STANCE") ), 
                       df_socioeconomic_stance_22)
                          
results_LPM <- lst(baseline_chars_by_irrigation_adoption,
                     "LPM: Drip Outcome" = broom::tidy(model_DI_6y),
                     " " = broom::glance(model_DI_6y),
                     "LPM: FLOOD Outcome" = broom::tidy(model_F_6y),
                     " " = broom::glance(model_F_6y) )

interaction_dfs <- lapply(ramthal_period_interaction_models, \(m) {
  cbind(fixest::coeftable(m) |> as.data.frame() |> tibble::rownames_to_column("term"),
        N = m$nobs, R2_adj = fixest::r2(m, "ar2"), R2_within = fixest::r2(m, "wr2"))
})

results_Barriers_II <- c(
  "% of users by location"= Chapter_Barriers_Proximity1,
  list(title <- data.frame(O = "REGRESSION MODELS FOR DISTANCE FROM WATER OUTLETS") ), 
  "Distance from water outlets - Regressions" = 
    lapply(Chapter_Barriers_Proximity3, \(m) tibble::rownames_to_column(as.data.frame(m), "term")),
  list(title <- data.frame(O = "REGRESSION MODELS FOR VEGETATION METRICS") ), 
  BEFORE, DURING, "VEGETATION METRICS - Relationships" =interaction_dfs
  )






writexl::write_xlsx(
  list(results_summary_1 = stack_dfs(results_summary_1),
       results_summary_2 = stack_dfs(results_summary_2),
       
       results_impact_reg_1 = stack_dfs(results_impact_reg_1),
       results_impact_reg_2 = stack_dfs(results_impact_reg_2),
       
       results_summary_3 = stack_dfs(results_summary_3),
       results_LPM = stack_dfs(results_LPM),
       
       results_Barriers_I = stack_dfs(Chapter_Barriers1),
       results_Barriers_II = stack_dfs(results_Barriers_II),
       
       chapte_4.2.1 = stack_dfs(chapter_results_4.2.1)),
  "C:/Users/Dan/OneDrive/results_summary.xlsx", col_names = FALSE)



