#' @export
get_cor_rgcca <- function(x, block = 1, comp = 1, cutoff = .5, metadata = NULL, ...) {
  correlate(
    x$blocks[[block]],
    x$Y[[block]][, comp, drop = FALSE],
    cutoff = cutoff,
    ...
  ) %>%
    pluck(1) %>%
    .[1, .[1, ] != 0] %>%
    enframe(name = "gene", value = "V1") %>%
    column_to_rownames("gene") %>%
    join_metadata(metadata) %>%
    rownames_to_column("ID") %>%
    pull(V1, name = "ID")
}

#' @export
get_ctr_rgcca <- function(x, block = 1, comp = 1, metadata = NULL) {
  res <- x$a[[block]][, comp, drop = FALSE] %>%
    .[. != 0, , drop = FALSE] %>%
    as.data.frame() %>%
    join_metadata(metadata)

  pull(res, 1) %>% set_names(rownames(res))
}

#' @export
join_metadata <- function(x, metadata = NULL) {
  if (!is.null(metadata)) {
    x <- x %>%
      set_rownames(rownames(.) %>% str_remove("^s-")) %>%
      rownames_to_column("ensembl_gene_id")%>%
      left_join(metadata, by = "ensembl_gene_id") %>%
      filter(gene_name != "") %>%
      mutate(gene_name2 = set_name_rna(gene_name)) %>%
      column_to_rownames("gene_name2") %>%
      select("V1")
  }
  x
}

#' @export
set_name_rna <- function(x) {
  snakecase::to_any_case(x, case = "none", sep_in = NULL, unique_sep = "_") %>% str_replace("_1", " (2)")
}

#' @export
plot_bar_rgcca <- function(x, n_max = 15, ...) {
    plot_bar(x, n_max = n_max, abs = TRUE, label_x = "value", threshold = 0, digits = 2, colour = "black", ...)
}


#' @export
plot_dim_rgcca <- function(a_rgcca, scores, legend = NULL, colour = brewer.pal(6, "Reds")[-1]) {
  list.map(
    names(a_rgcca$blocks),
    f(x) ~{
      as.data.frame(a_rgcca$Y[[x]]) %>%
        mutate (var = scores) %>%
        plot_dimred(
          paste("Comp.", seq(2)),
          a_rgcca$AVE$AVE_X[[x]] * 100,
          axis_text = TRUE,
          geom = "text",
          legend = legend,
          colour = colour
        ) + ggtitle(x)
    }
  )
}
