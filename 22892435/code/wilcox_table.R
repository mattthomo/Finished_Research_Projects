# this function serves to create a tibble from the wilcox test results to be plotted later

wilcox_table <- function(){

    wilcox_results_long <- tibble(
        `Test Component` = c("Test Statistic", "p-value", "Alternative hypothesis"),
        `Result` = c("W = 112,413,608",
                     "0.000",
                     "True location shift is less than 0")
    )

    wilcox_results_long
}