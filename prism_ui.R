# Presentation-only adapter: preserve the original UI nodes, IDs and handlers.
prism_flat_ui <- function(nodes) {
  result <- list()
  for (node in nodes) {
    if (inherits(node, 'shiny.tag.list')) result <- c(result, prism_flat_ui(node))
    else result <- c(result, list(node))
  }
  result
}
prism_section_cards <- function(nodes) {
  nodes <- prism_flat_ui(nodes)
  result <- list(); section <- list()
  flush <- function() {
    if (length(section)) result[[length(result) + 1L]] <<- shiny::div(class='prism-card', section)
    section <<- list()
  }
  for (node in nodes) {
    heading <- inherits(node, 'shiny.tag') && identical(node$name, 'h3')
    if (heading) { flush(); section <- list(node) }
    else if (length(section)) section <- c(section, list(node))
    else result <- c(result, list(node))
  }
  flush()
  result
}
prism_style_ui <- function(ui) {
  walk <- function(node, context = NULL) {
    if (inherits(node, 'shiny.tag')) {
      value <- node$attribs[['data-value']]
      is_pane <- identical(node$name, 'div') && grepl('(^| )tab-pane( |$)', paste(node$attribs$class, collapse=' '))
      # Data1, including its team's audio UI, already defines the reference design.
      if (is_pane && identical(value, 'Data 1 · Stay or Spread')) return(node)
      top <- is_pane && !is.null(value) && value %in% c('PCA','Data 2 · Migration & Language','AI')
      if (top) context <- if (value=='PCA') 'pca' else if (value=='AI') 'ai' else 'data2'
      node$children <- lapply(node$children, walk, context=context)
      if (is_pane && !is.null(context)) {
        # Leaf PCA panels and Data2/AI receive cards at existing section headings.
        if (!top || context!='pca') node$children <- prism_section_cards(node$children)
        if (top) node$children <- list(shiny::div(class=paste('prism-page',paste0('prism-',context)), node$children))
      }
      node
    } else if (is.list(node) && !inherits(node, 'html_dependency')) {
      for (i in seq_along(node)) node[i] <- list(walk(node[[i]], context))
      node
    } else node
  }
  shiny::tagList(
    shiny::tags$head(shiny::tags$link(rel='stylesheet',type='text/css',href='prism-theme.css?v=1')),
    shiny::div(class='prism-app',walk(ui))
  )
}
