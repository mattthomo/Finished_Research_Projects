create_logit_table2 <- function(model, title) {
    # Load required libraries
    library(knitr)
    library(kableExtra)
    library(broom)
    library(dplyr)

    # Extract coefficients with broom
    tidy_coef <- broom::tidy(model, conf.int = FALSE)

    # Function to compute McFadden's R-squared
    get_mcfadden <- function(model) {
        null_model <- update(model, ~ 1)
        mcfadden <- 1 - as.numeric(logLik(model) / logLik(null_model))
        return(mcfadden)
    }

    # Format estimates with significance stars and standard errors
    tidy_coef <- tidy_coef %>%
        mutate(
            stars = case_when(
                p.value < 0.01 ~ "***",
                p.value < 0.05 ~ "**",
                p.value < 0.1 ~ "*",
                TRUE ~ ""
            ),
            formatted = sprintf("%.3f (%.3f)%s", estimate, std.error, stars),
            Term = term
        ) %>%
        select(Term, formatted)

    # Add model statistics
    stats <- data.frame(
        Term = c("McFadden's R²", "Observations"),
        formatted = c(
            sprintf("%.3f", get_mcfadden(model)),
            format(nobs(model), big.mark = ",")
        ),
        stringsAsFactors = FALSE
    )

    # Combine coefficient and statistics tables
    final_table <- bind_rows(tidy_coef, stats)

    # Set column names
    colnames(final_table) <- c("Predictor", "Estimate (SE)")

    # Create the table
    n_coef <- nrow(tidy_coef)

    table_output <- final_table %>%
        kable(
            format = "latex",
            caption = title,
            align = c("l", "c"),
            booktabs = TRUE,
            col.names = c("Predictor", "Estimate"),
            escape = FALSE
        ) %>%
        kable_styling(
            latex_options = c("hold_position", "striped"),
            full_width = FALSE,
            font_size = 8
        ) %>%
        # Add horizontal line above McFadden's R² (before the statistics section)
        row_spec(n_coef, hline_after = TRUE) %>%
        # Remove booktabs formatting for the statistics rows
        row_spec((n_coef + 1):nrow(final_table),
                 extra_latex_after = "\\arrayrulewidth=0.4pt") %>%
        add_header_above(c(" " = 1, "Dependent variable: Male industry = 1" = ncol(final_table) - 1))#%>%
        # footnote(
        #     general = "Standard errors in parentheses. * p<0.1; ** p<0.05; *** p<0.01",
        #     general_title = "Note: ",
        #     escape = FALSE,
        #     footnote_as_chunk = F,
        #     threeparttable = F
        # )

    return(table_output)
}
