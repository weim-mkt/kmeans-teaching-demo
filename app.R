# K-means Iteration Explorer Shiny App

suppressPackageStartupMessages({
    library(shiny)
    library(ggplot2)
    library(dplyr)
    library(purrr)
    library(readr)
})

utils::globalVariables(c("cluster", "step", "label"))

assign_clusters <- function(data_matrix, centroids) {
    if (nrow(centroids) == 0L) {
        return(rep(NA_integer_, nrow(data_matrix)))
    }
    apply(data_matrix, 1, function(row) {
        row_matrix <- matrix(row, nrow = nrow(centroids), ncol = ncol(centroids), byrow = TRUE)
        dists <- rowSums((centroids - row_matrix)^2)
        which.min(dists)
    })
}

update_centroids <- function(data_matrix, clusters, k, centroids) {
    new_centroids <- centroids
    for (cluster_id in seq_len(k)) {
        cluster_points <- data_matrix[clusters == cluster_id, , drop = FALSE]
        if (nrow(cluster_points) == 0) {
            replacement_index <- sample.int(nrow(data_matrix), 1)
            new_centroids[cluster_id, ] <- data_matrix[replacement_index, ]
        } else {
            new_centroids[cluster_id, ] <- colMeans(cluster_points, na.rm = TRUE)
        }
    }
    new_centroids
}

kmeans_with_history <- function(data_matrix, k, max_iter = 50, seed = NULL) {
    if (!is.null(seed)) {
        set.seed(seed)
    }

    n <- nrow(data_matrix)
    if (n == 0L) {
        stop("No rows available for clustering.")
    }
    if (k > n) {
        stop("Number of clusters must be less than or equal to the number of rows.")
    }

    initial_indices <- sample.int(n, k)
    centroids <- data_matrix[initial_indices, , drop = FALSE]

    history <- list(
        list(
            iteration = 0,
            step = "initial",
            label = "Initial random centroids",
            centroids = centroids,
            clusters = rep(NA_integer_, n)
        )
    )

    total_iterations <- 0L
    for (iter in seq_len(max_iter)) {
        clusters <- assign_clusters(data_matrix, centroids)
        history[[length(history) + 1]] <- list(
            iteration = iter,
            step = "assignment",
            label = paste0("Iteration ", iter, ": cluster assignment"),
            centroids = centroids,
            clusters = clusters
        )

        new_centroids <- update_centroids(data_matrix, clusters, k, centroids)
        history[[length(history) + 1]] <- list(
            iteration = iter,
            step = "centroid_update",
            label = paste0("Iteration ", iter, ": centroid update"),
            centroids = new_centroids,
            clusters = clusters
        )

        total_iterations <- iter
        if (max(abs(new_centroids - centroids)) < 1e-6) {
            break
        }

        centroids <- new_centroids
    }

    list(history = history, total_iterations = total_iterations)
}

read_uploaded_data <- function(upload) {
    ext <- tolower(tools::file_ext(upload$name))

    switch(ext,
        csv = readr::read_csv(upload$datapath, show_col_types = FALSE),
        tsv = readr::read_tsv(upload$datapath, show_col_types = FALSE),
        txt = readr::read_delim(upload$datapath, delim = "\t", show_col_types = FALSE),
        rds = readRDS(upload$datapath),
        stop("Unsupported file type. Please upload a CSV, TSV, TXT, or RDS file.")
    )
}

generate_default_data <- function(n = 200, seed = 42) {
    set.seed(seed)
    
    # Segment 1: Lower income, lower spending
    n1 <- n / 2
    income1 <- rnorm(n1, mean = 35000, sd = 8000)
    total_spending1 <- 0.4 * income1 + rnorm(n1, mean = 2000, sd = 3000)
    
    # Segment 2: Higher income, higher spending
    n2 <- n - n1
    income2 <- rnorm(n2, mean = 75000, sd = 12000)
    total_spending2 <- 0.5 * income2 + rnorm(n2, mean = 5000, sd = 4000)
    
    data.frame(
        income = c(income1, income2),
        total_spending = c(total_spending1, total_spending2)
    )
}

ui <- fluidPage(
    titlePanel("Marketing Analytics Week 4: How K-Means Algorithm Works"),
    sidebarLayout(
        sidebarPanel(
            fileInput(
                "dataset",
                "Upload dataset (optional - default data provided)",
                accept = c(".csv", ".tsv", ".txt", ".rds", ".RDS")
            ),
            uiOutput("column_selectors"),
            numericInput("clusters", "Number of clusters (k)", value = 3, min = 1, step = 1),
            numericInput("max_iter", "Maximum iterations", value = 15, min = 1, step = 1),
            numericInput("seed", "Random seed", value = 123, min = 1, step = 1),
            actionButton("run", "Run K-means", class = "btn-primary"),
            hr(),
            uiOutput("iteration_controls"),
            checkboxInput("show_paths", "Show centroid paths", value = TRUE),
            width = 4
        ),
        mainPanel(
            tabsetPanel(
                tabPanel("Plot", plotOutput("kmeans_plot", height = "500px")),
                tabPanel("Centroids", tableOutput("centroid_table")),
                tabPanel("Summary", verbatimTextOutput("summary_text"))
            ),
            width = 8
        )
    ),
    tags$div(
        style = "position: fixed; bottom: 10px; right: 15px; font-size: 12px; color: #888;",
        "R is the best language in the world! ",
    )
)

server <- function(input, output, session) {
    dataset <- reactive({
        upload <- input$dataset
        
        # If no file uploaded, use default simulated data
        if (is.null(upload)) {
            return(generate_default_data())
        }

        tryCatch(
            {
                data <- read_uploaded_data(upload)
                validate(need(is.data.frame(data), "Uploaded file must parse into a data frame."))
                data
            },
            error = function(e) {
                showNotification(conditionMessage(e), type = "error")
                NULL
            }
        )
    })

    numeric_columns <- reactive({
        data <- dataset()
        req(data)

        nums <- data %>% dplyr::select(where(is.numeric))
        colnames(nums)
    })

    output$column_selectors <- renderUI({
        cols <- numeric_columns()
        req(length(cols) >= 2)

        tagList(
            helpText("Select numeric columns for clustering and visualization."),
            selectizeInput(
                "available_vars",
                "Variables available",
                choices = cols,
                selected = cols,
                multiple = TRUE,
                options = list(plugins = list("remove_button"), placeholder = "Choose numeric variables")
            ),
            selectizeInput(
                "feature_cols",
                "Columns used in K-means",
                choices = cols,
                selected = cols[seq_len(min(3, length(cols)))],
                multiple = TRUE,
                options = list(plugins = list("remove_button"))
            ),
            selectInput(
                "plot_x",
                "X-axis column",
                choices = cols,
                selected = cols[1],
                multiple = FALSE
            ),
            selectInput(
                "plot_y",
                "Y-axis column",
                choices = cols,
                selected = cols[min(2, length(cols))],
                multiple = FALSE
            )
        )
    })

    observeEvent(dataset(),
        {
            cols <- numeric_columns()
            if (length(cols) < 2) {
                return()
            }

            default_features <- cols[seq_len(min(3, length(cols)))]
            default_y <- cols[min(2, length(cols))]

            updateSelectizeInput(session, "available_vars", choices = cols, selected = cols, server = TRUE)
            updateSelectizeInput(session, "feature_cols", choices = cols, selected = default_features, server = TRUE)
            updateSelectInput(session, "plot_x", choices = cols, selected = cols[1])
            updateSelectInput(session, "plot_y", choices = cols, selected = default_y)
        },
        ignoreNULL = FALSE
    )

    observeEvent(input$available_vars, {
        cols <- input$available_vars
        cols <- cols[cols %in% numeric_columns()]
        if (length(cols) == 0) {
            return()
        }

        current_features <- input$feature_cols
        new_features <- intersect(current_features, cols)
        if (length(new_features) < min(2, length(cols))) {
            take_n <- if (length(cols) >= 2) 2 else 1
            new_features <- cols[seq_len(take_n)]
        }
        updateSelectizeInput(session, "feature_cols", choices = cols, selected = unique(new_features), server = TRUE)

        plot_x <- input$plot_x
        plot_y <- input$plot_y

        if (is.null(plot_x) || !(plot_x %in% cols)) {
            plot_x <- cols[1]
        }
        updateSelectInput(session, "plot_x", choices = cols, selected = plot_x)

        if (is.null(plot_y) || !(plot_y %in% cols) || (plot_y == plot_x && length(cols) > 1)) {
            alt_choices <- setdiff(cols, plot_x)
            if (length(alt_choices) == 0) {
                plot_y <- cols[1]
            } else {
                plot_y <- alt_choices[1]
            }
        }
        updateSelectInput(session, "plot_y", choices = cols, selected = plot_y)
    })

    kmeans_result <- eventReactive(input$run, {
        data <- dataset()
        req(data)

        numeric_cols <- numeric_columns()
        validate(need(length(numeric_cols) >= 2, "Dataset must contain at least two numeric columns."))

        available_cols <- input$available_vars
        if (is.null(available_cols) || length(available_cols) == 0) {
            available_cols <- numeric_cols
        }
        available_cols <- intersect(available_cols, numeric_cols)

        validate(need(length(available_cols) >= 2, "Select at least two numeric variables in 'Variables available'."))

        feature_cols <- intersect(input$feature_cols, available_cols)
        plot_cols <- c(input$plot_x, input$plot_y)

        validate(
            need(!is.null(feature_cols) && length(feature_cols) >= 2, "Select at least two columns for K-means."),
            need(all(plot_cols %in% available_cols), "Plot axes must be among the available variables."),
            need(input$clusters >= 1, "Number of clusters must be at least 1."),
            need(input$max_iter >= 1, "Maximum iterations must be at least 1.")
        )

        feature_cols <- unique(c(feature_cols, plot_cols))

        selected_data <- data %>% dplyr::select(all_of(feature_cols))
        complete_idx <- stats::complete.cases(selected_data)

        validate(need(any(complete_idx), "Selected columns contain only missing values. Please adjust selections or clean the data."))

        removed_rows <- sum(!complete_idx)
        cleaned_data <- data[complete_idx, , drop = FALSE]
        cleaned_selected <- selected_data[complete_idx, , drop = FALSE]

        data_matrix <- as.matrix(cleaned_selected)

        validate(need(nrow(data_matrix) >= input$clusters, "After removing missing values, the number of observations must be at least the number of clusters."))

        if (removed_rows > 0) {
            showNotification(
                paste(removed_rows, "row(s) containing missing values were removed before clustering."),
                type = "message"
            )
        }

        out <- kmeans_with_history(
            data_matrix = data_matrix,
            k = input$clusters,
            max_iter = input$max_iter,
            seed = input$seed
        )

        list(
            history = out$history,
            total_iterations = out$total_iterations,
            data = cleaned_data,
            features = feature_cols,
            plot_x = input$plot_x,
            plot_y = input$plot_y,
            k = input$clusters,
            rows_removed = removed_rows
        )
    })

    output$iteration_controls <- renderUI({
        result <- kmeans_result()
        req(result)

        steps <- length(result$history)
        sliderInput(
            "iteration_step",
            label = paste0("Iteration step (1 - ", steps, ")"),
            min = 1,
            max = steps,
            value = steps,
            step = 1,
            animate = animationOptions(interval = 800, loop = FALSE)
        )
    })

    centroid_paths <- reactive({
        result <- kmeans_result()
        req(result)

        plot_cols <- c(result$plot_x, result$plot_y)
        history <- result$history

        centroids_list <- map(seq_along(history), function(idx) {
            state <- history[[idx]]
            centroids <- as.data.frame(state$centroids)
            if (ncol(centroids) == 0) {
                return(NULL)
            }
            centroids$cluster <- factor(seq_len(nrow(state$centroids)))
            centroids$step <- idx
            centroids$label <- state$label
            centroids
        })

        centroids_df <- compact(centroids_list)
        req(length(centroids_df) > 0)

        centroids_df <- bind_rows(centroids_df)
        cols_to_keep <- c(plot_cols, "cluster", "step", "label")
        cols_to_keep <- cols_to_keep[cols_to_keep %in% colnames(centroids_df)]
        centroids_df[, cols_to_keep, drop = FALSE]
    })

    output$kmeans_plot <- renderPlot({
        result <- kmeans_result()
        req(result)

        step <- input$iteration_step
        req(step)

        state <- result$history[[step]]
        plot_cols <- c(result$plot_x, result$plot_y)

        data_for_plot <- result$data %>%
            dplyr::select(all_of(plot_cols))

        clusters <- state$clusters
        
        # For initial iteration (step 0), show all data points in gray
        if (all(is.na(clusters))) {
            plot_df <- data_for_plot %>%
                mutate(cluster = "Unassigned")
        } else {
            cluster_factor <- factor(clusters, levels = seq_len(result$k), labels = paste("Cluster", seq_len(result$k)))
            cluster_factor[is.na(cluster_factor)] <- "Unassigned"
            
            plot_df <- data_for_plot %>%
                mutate(cluster = cluster_factor)
        }

        centroids <- as.data.frame(state$centroids)
        centroids <- centroids %>%
            mutate(cluster = factor(paste("Cluster", seq_len(nrow(centroids))), 
                                   levels = levels(plot_df$cluster)))

        gg <- ggplot(plot_df, aes_string(x = result$plot_x, y = result$plot_y, color = "cluster")) +
            geom_point(size = 2, alpha = 0.8) +
            scale_color_brewer(palette = "Set2", na.translate = FALSE) +
            scale_fill_brewer(palette = "Set2", na.translate = FALSE) +
            theme_minimal(base_size = 14) +
            labs(
                title = state$label,
                color = "Cluster"
            )

        if (ncol(centroids) >= 2) {
            gg <- gg +
                geom_point(
                    data = centroids,
                    aes_string(x = result$plot_x, y = result$plot_y, color = "cluster"),
                    fill = "yellow",
                    shape = 24,
                    size = 8,
                    stroke = 3,
                    alpha = 1
                )
        }

        if (isTRUE(input$show_paths)) {
            paths <- centroid_paths()
            if (!is.null(paths) && nrow(paths) > 0) {
                gg <- gg +
                    geom_path(
                        data = paths,
                        aes_string(x = result$plot_x, y = result$plot_y, group = "cluster", color = "cluster"),
                        linewidth = 1,
                        inherit.aes = FALSE,
                        alpha = 0.6
                    )
            }
        }

        gg
    })

    output$centroid_table <- renderTable({
        result <- kmeans_result()
        req(result)

        step <- input$iteration_step
        req(step)

        state <- result$history[[step]]
        centroids <- as.data.frame(state$centroids)
        if (nrow(centroids) == 0) {
            return(NULL)
        }

        centroids$cluster <- paste("Cluster", seq_len(nrow(centroids)))
        ordered_cols <- c("cluster", setdiff(colnames(centroids), "cluster"))
        centroids <- centroids[, ordered_cols, drop = FALSE]
        centroids
    })

    output$summary_text <- renderPrint({
        result <- kmeans_result()
        req(result)

        total_steps <- length(result$history)
        cat("Total iterations until convergence:", result$total_iterations, "\n")
        cat("Total recorded steps (including assignments and updates):", total_steps, "\n")
        if (!is.null(result$rows_removed) && result$rows_removed > 0) {
            cat(result$rows_removed, "row(s) containing missing values were removed before clustering.\n")
        }

        if (!is.null(input$iteration_step)) {
            state <- result$history[[input$iteration_step]]
            cat("Current step:", input$iteration_step, "-", state$label, "\n")
            if (!all(is.na(state$clusters))) {
                cluster_sizes <- table(state$clusters)
                cat("Cluster sizes:\n")
                print(cluster_sizes)
            }
        }
    })
}

shinyApp(ui = ui, server = server)
