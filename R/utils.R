#' Create Plot Function
#'
#' Creates various types of plots for data visualization in the StepReg Shiny application.
#'
#' @param plot_type_value Character string specifying the type of plot to create.
#'   Options include: "Bar plot", "Box plot", "Correlation plot", "Density plot",
#'   "Dot plot", "Histogram", "QQ plot", "Scatter and Line plot".
#' @param var_plot_value Character vector of variable names to plot.
#' @param data_value Data frame containing the data to plot.
#'
#' @return A list of ggplot objects or a single ggplot object depending on the plot type.
#'
#' @importFrom ggplot2 ggplot geom_bar geom_boxplot geom_density geom_dotplot geom_histogram geom_point stat_qq stat_qq_line stat_smooth theme_bw aes labs scale_y_continuous facet_wrap
#' @importFrom dplyr %>% select all_of .data
#' @importFrom tidyr gather
#' @importFrom ggcorrplot ggcorrplot
#' @importFrom stats cor
#'
createPlot <- function(plot_type_value, var_plot_value, data_value) {
  plot_type <- switch(
    plot_type_value,
    "Bar plot" = {
      # Create a bar plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(x = .data[[var]])) +
          geom_bar() +
          labs(title = paste("Bar Plot of", var), x = var)
      })
    },
    "Box plot" = {
      # Create a box plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(y = .data[[var]])) +
          geom_boxplot() +
          labs(title = paste("Box Plot of", var), x = var) + 
          scale_y_continuous(labels = NULL)})
    },
    "Correlation plot" = {
      # Create a Correlation plot for each selected variable
      corr <- round(cor(select(data_value, all_of(var_plot_value))), 1)
      p <- list(corr %>% ggcorrplot::ggcorrplot(hc.order = TRUE, type = "lower", lab = TRUE))
    },
    "Density plot" = {
      # Create a density plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(.data[[var]])) +
          geom_density() +
          labs(title = paste("Density Plot of", var), x = var) + 
          scale_y_continuous(labels = NULL)
      })
    },
    "Dot plot" = {
      # Create a dot plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(.data[[var]])) +
          geom_dotplot() +
          labs(title = paste("Dot Plot of", var), x = var) + 
          scale_y_continuous(labels = NULL)
      })
    },
    "Histogram" = {
      # Create a histogram plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(.data[[var]])) +
          geom_histogram() +
          labs(title = paste("Histogram Plot of", var), x = var) + 
          scale_y_continuous(labels = NULL)
      })
    },
    "QQ plot" = {
      # Create a qq plot for each selected variable
      lapply(var_plot_value, function(var) {
        data_value %>% 
          ggplot(aes(sample = .data[[var]])) +
          stat_qq() + 
          stat_qq_line() +
          labs(title = paste("QQ Plot of", var), x = var) + 
          scale_y_continuous(labels = NULL)
      })
    },
    "Scatter and Line plot" = {
      # Create a scatter plot for each selected variable
      lapply(var_plot_value, function(var) {
        plot_data <- data_value %>% 
          select(all_of(var_plot_value)) %>% 
          gather(-{{var}}, key = "var", value = "var_value")
        
        plot_data %>%
          ggplot(aes(x = .data$var_value, y = .data[[var]])) +
          geom_point() +
          stat_smooth() +
          facet_wrap(~ .data$var, scales = "free") +
          theme_bw()
      })
    }
    # "Pairs plot" = {
    #   # Create a pairs plot
    #   data_value %>% 
    #     select(all_of(var_plot_value)) %>% 
    #     ggpairs
    # }
  )
  return(plot_type)
}

#' Parse Grouped Terms
#'
#' Converts the text of the "Grouped terms" box into the \code{group} argument
#' of \code{\link[StepReg]{stepwise}}: terms of a group are separated by commas
#' and groups by semicolons.
#'
#' @param text Character string, e.g. \code{"x1, x2, x1:x2; x3, x4"}.
#'
#' @return \code{NULL} for an empty string, otherwise a list of character vectors.
#'
#' @noRd
parseGroups <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) return(NULL)
  groups <- lapply(strsplit(strsplit(text, ";", fixed = TRUE)[[1]], ",", fixed = TRUE), function(g) {
    g <- gsub("\\s+", "", g)
    g[nzchar(g)]
  })
  groups <- groups[lengths(groups) > 0]
  if (length(groups) == 0) NULL else groups
}

#' StepReg Citation
#'
#' Reads the citation of the installed 'StepReg' package.
#'
#' @param style Either "text" or "bibtex".
#'
#' @return A character string.
#'
#' @importFrom utils citation toBibtex
#'
#' @noRd
stepregCitation <- function(style = c("text", "bibtex")) {
  style <- match.arg(style)
  tryCatch({
    cit <- citation("StepReg")
    if (style == "text") {
      paste(format(cit, style = "text"), collapse = "\n")
    } else {
      paste(toBibtex(cit), collapse = "\n")
    }
  }, error = function(e) {
    "Li J, Hu K, Lu X, Sotelo CB, Nayak S, Lodato MA, Liu W, Zhu LJ (2026). StepReg: A Comprehensive and Intuitive R Package for Stepwise Regression Analysis. The R Journal, 18(1), 188-205. doi:10.32614/RJ-2026-005."
  })
}

#' Version of the App
#'
#' The package name is held in a variable: a literal name in packageVersion()
#' would make deployment tools (rsconnect) list StepRegShiny as a dependency
#' of the standalone app in inst/shiny, which does not need it.
#'
#' @return The installed StepRegShiny version, or "standalone app".
#'
#' @noRd
appVersion <- function() {
  pkg <- "StepRegShiny"
  tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "standalone app")
}

#' Report Template
#'
#' Path of report.Rmd: in the installed package, or next to app.R when the
#' standalone app is deployed without the package.
#'
#' @return A file path.
#'
#' @noRd
reportTemplate <- function() {
  pkg <- "StepRegShiny"
  path <- system.file("shiny", "report.Rmd", package = pkg)
  if (!nzchar(path)) path <- "report.Rmd"
  path
}
