test_that("unite_metadata adds the combined column", {
    united <- unite_metadata(
        small_example_dataset, c("Mutation_Status", "Treatment"))
    expect_equal(
        as.character(united[["Mutation_Status_by_Treatment"]]),
        paste(small_example_dataset$Mutation_Status,
              small_example_dataset$Treatment, sep = "_"))
    expect_equal(colnames(united), colnames(small_example_dataset))
})

test_that("several metadata variables can be plotted together", {
    object <- shiny::reactiveVal(small_example_dataset)
    shiny::testServer(
        plotDimRed,
        args = list(
            object = object,
            plot_types = shiny::reactive(list_plot_types(object())),
            featureType = shiny::reactive("gene"),
            organism_type = shiny::reactive("human"),
            reductions = shiny::reactive(reducedDimNames(object()))),
        {
            session$setInputs(
                plottype = c("Mutation_Status", "Treatment"),
                embedding = "PCA", dim1 = 1, dim2 = 2, dotSize = 1)
            expect_match(as.character(output$dplot), "plotly|data")
            expect_equal(selected_plot(), "Mutation_Status_by_Treatment")
        })
})

test_that("changing embedding parameters updates the object", {
    object <- shiny::reactiveVal(small_example_dataset)
    before <- reducedDim(small_example_dataset, "UMAP")
    shiny::testServer(
        function(id, object) {
            shiny::moduleServer(id, function(input, output, session) {
                shiny::observeEvent(input$go, changeEmbedParams("embed", object))
            })
        },
        args = list(id = "outer", object = object),
        {
            session$setInputs(
                `embed-dims` = as.character(1:5), `embed-minDist` = 0.5,
                `embed-negativeSampleRate` = 5)
            session$setInputs(go = 1)
            after <- reducedDim(object(), "UMAP")
            expect_equal(dim(after), dim(before))
            expect_false(isTRUE(all.equal(after, before,
                                          check.attributes = FALSE)))
        })
})

test_that("differential expression module lists the compared cells", {
    sce <- small_example_dataset
    sce[["gene_snn_res.0.6"]] <- factor(rep(1:2, length.out = ncol(sce)))
    shiny::testServer(
        diffex,
        args = list(
            object = shiny::reactiveVal(sce),
            featureType = shiny::reactive("gene"),
            selected_cells = shiny::reactive(character())),
        {
            session$setInputs(
                diffex_scheme = "louvain", objectResolution = 0.6,
                cluster1 = 1, cluster2 = 2)
            clusters <- session$returned$cluster_list()
            expect_equal(clusters$cluster1,
                         colnames(sce)[c(TRUE, FALSE)])
            expect_equal(clusters$cluster2,
                         colnames(sce)[c(FALSE, TRUE)])
        })
})

test_that("every test offered in the app is supported", {
    offered <- eval(formals(diffex)$tests)
    expect_true(all(offered %in% eval(formals(sce_de)$tests)))
})

test_that("subset_by_colData keeps listed cells and their metadata", {
    cells <- colnames(small_example_dataset)[c(20, 3, 7)]
    kept <- small_example_dataset[, c(3, 7, 20)]
    csv <- withr::local_tempfile()
    writeLines(c("sample_id", cells), csv)
    subset <- subset_by_colData(csv, small_example_dataset)
    expect_equal(colData(subset), colData(kept))
})

test_that("uploaded metadata is matched to cells by name", {
    cells <- colnames(small_example_dataset)
    csv <- withr::local_tempfile()
    write.csv(data.frame(cell = rev(cells), label = rev(cells)), csv,
              row.names = FALSE)
    updated <- update_metadata_from_csv(csv, small_example_dataset)
    expect_equal(colnames(updated), cells)
    expect_equal(updated$label, cells)
    write.csv(data.frame(cell = cells[-1], label = "a"), csv,
              row.names = FALSE)
    expect_error(update_metadata_from_csv(csv, small_example_dataset),
                 "missing")
})

test_that("all functions used by the package are defined", {
    ns <- asNamespace("chevreulShiny")
    undefined <- lapply(ls(ns, all.names = TRUE), function(name) {
        object <- get(name, ns)
        if (!is.function(object)) return(NULL)
        used <- codetools::findGlobals(object, merge = FALSE)$functions
        used[!vapply(used, exists, logical(1), envir = ns)]
    })
    expect_setequal(unlist(undefined), character())
})
