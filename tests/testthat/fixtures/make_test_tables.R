mat_crude <- matrix(c(290, 352, 286, 933), nrow = 2, byrow = TRUE)
epi_tab_crude <- stats::addmargins(as.table(mat_crude),
                             FUN = list(Total = sum),
                             quiet = TRUE)
mat_crude_ir <- matrix(c(100, 150, 14050, 16980), nrow=2, byrow=TRUE)
epi_tab_crude_ir <- stats::addmargins(as.table(mat_crude_ir), margin = 2, FUN = list(Total = sum),
                         quiet = TRUE)

saveRDS(epi_tab_crude, "tests/testthat/fixtures/epi_tab_crude.rds")
saveRDS(epi_tab_crude_ir, "tests/testthat/fixtures/epi_tab_crude_ir.rds")

# make stratified lists
mat_strat_1 <- matrix(c(163, 269, 178, 686), nrow = 2, byrow = TRUE)
mat_strat_2 <- matrix(c(127, 83, 108, 247), nrow = 2, byrow = TRUE)
epi_tab_strat_1 <- stats::addmargins(as.table(mat_strat_1),
                                   FUN = list(Total = sum),
                                   quiet = TRUE)
epi_tab_strat_2 <- stats::addmargins(as.table(mat_strat_2),
                                     FUN = list(Total = sum),
                                     quiet = TRUE)

mat_strat_ir <- matrix(c(59, 40, 7834, 11000), nrow = 2, byrow = TRUE)
epi_tab_strat <- stats::addmargins(as.table(mat_strat_ir), margin = 2, FUN = list(Total = sum),
                                   quiet = TRUE)

saveRDS(list(epi_tab_strat_1, epi_tab_strat_2),
        "tests/testthat/fixtures/epi_tab_strat.rds")
saveRDS(list(epi_tab_crude_ir, epi_tab_strat),
        "tests/testthat/fixtures/epi_tab_strat_ir.rds")
