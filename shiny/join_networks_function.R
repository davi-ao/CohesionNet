read_network_xlsx = function(path, file_label = basename(path)) {
  sheets = openxlsx::getSheetNames(path)
  sheet_lower = tolower(sheets)

  vertices_idx = match('vertices', sheet_lower)
  edges_idx = match('edges', sheet_lower)

  if (is.na(vertices_idx) || is.na(edges_idx)) {
    stop(sprintf(
      'File "%s" must contain both "Vertices" and "Edges" sheets.',
      file_label
    ))
  }

  vertices_df = openxlsx::read.xlsx(path, sheet = sheets[vertices_idx])
  edges_df = openxlsx::read.xlsx(path, sheet = sheets[edges_idx])

  if (!is.data.frame(vertices_df) || !('Id' %in% names(vertices_df))) {
    stop(sprintf(
      'The "Vertices" sheet in "%s" must contain an "Id" column.',
      file_label
    ))
  }

  if (!is.data.frame(edges_df) || !all(c('Source', 'Target') %in% names(edges_df))) {
    stop(sprintf(
      'The "Edges" sheet in "%s" must contain "Source" and "Target" columns.',
      file_label
    ))
  }

  v_id = as.character(vertices_df$Id)
  if ('Label' %in% names(vertices_df)) {
    v_label = as.character(vertices_df$Label)
    v_label = ifelse(is.na(v_label) | v_label == '', v_id, v_label)
  } else {
    v_label = v_id
  }

  valid_v = !is.na(v_id) & v_id != ''
  v_id = v_id[valid_v]
  v_label = v_label[valid_v]
  keep_v = !duplicated(v_id)
  vertices_for_graph = data.frame(
    Id = v_id[keep_v],
    Label = v_label[keep_v],
    stringsAsFactors = FALSE
  )

  if (nrow(edges_df) > 0L) {
    edges_df$Source = as.character(edges_df$Source)
    edges_df$Target = as.character(edges_df$Target)
    ok_e = !is.na(edges_df$Source) & edges_df$Source != '' &
      !is.na(edges_df$Target) & edges_df$Target != ''
    edges_df = edges_df[ok_e, , drop = FALSE]
  }

  is_directed = ('Type' %in% names(edges_df)) &&
    any(tolower(as.character(edges_df$Type)) == 'directed', na.rm = TRUE)

  if (nrow(edges_df) > 0L) {
    edge_vertex_ids = unique(c(edges_df$Source, edges_df$Target))
    missing_ids = setdiff(edge_vertex_ids, vertices_for_graph$Id)
    if (length(missing_ids) > 0L) {
      vertices_for_graph = rbind(
        vertices_for_graph,
        data.frame(Id = missing_ids, Label = missing_ids, stringsAsFactors = FALSE)
      )
    }

    if ('Weight' %in% names(edges_df)) {
      edges_df$Weight = suppressWarnings(as.numeric(edges_df$Weight))
      edges_df$Weight[is.na(edges_df$Weight)] = 1
    }

    if ('CohesionEdge' %in% names(edges_df)) {
      edges_df$CohesionEdge = suppressWarnings(as.numeric(edges_df$CohesionEdge))
      edges_df$CohesionEdge[is.na(edges_df$CohesionEdge)] = 0
    }

    if ('IF' %in% names(edges_df)) {
      edges_df$IF = suppressWarnings(as.numeric(edges_df$IF))
    }

    other_cols = setdiff(names(edges_df), c('Source', 'Target'))
    edges_for_graph = edges_df[, c('Source', 'Target', other_cols), drop = FALSE]

    g = igraph::graph_from_data_frame(
      d = edges_for_graph,
      directed = is_directed,
      vertices = vertices_for_graph
    )
  } else {
    g = igraph::make_empty_graph(n = 0, directed = is_directed)
    if (nrow(vertices_for_graph) > 0L) {
      g = igraph::add_vertices(
        g,
        nrow(vertices_for_graph),
        name = vertices_for_graph$Id,
        Label = vertices_for_graph$Label
      )
    }
  }

  g
}

.rbind_fill = function(df_list) {
  if (length(df_list) == 0L) {
    return(data.frame(stringsAsFactors = FALSE))
  }
  all_cols = unique(unlist(lapply(df_list, names), use.names = FALSE))
  filled = lapply(df_list, function(df) {
    missing_cols = setdiff(all_cols, names(df))
    if (length(missing_cols) > 0L) {
      for (col in missing_cols) {
        df[[col]] = rep(NA, nrow(df))
      }
    }
    df[, all_cols, drop = FALSE]
  })
  do.call(rbind, filled)
}

join_networks = function(graphs, multiple_edges = 'sum', remove_loops = TRUE) {
  if (!is.list(graphs) || length(graphs) < 1L || !all(vapply(graphs, igraph::is_igraph, logical(1)))) {
    stop('All inputs to join_networks must be valid igraph objects.')
  }

  mode = as.character(multiple_edges)
  if (!(mode %in% c('sum', 'remove', 'mean', 'max', 'keep'))) {
    stop(sprintf('Unsupported multiple_edges option: "%s".', mode))
  }

  is_directed = any(vapply(graphs, igraph::is_directed, logical(1)))

  vertex_tables = lapply(graphs, function(g) {
    v_df = igraph::as_data_frame(g, what = 'vertices')
    if (nrow(v_df) == 0L) {
      return(data.frame(name = character(0), Label = character(0), stringsAsFactors = FALSE))
    }
    v_name = if ('name' %in% names(v_df)) {
      as.character(v_df$name)
    } else {
      as.character(seq_len(nrow(v_df)))
    }
    v_label = if ('Label' %in% names(v_df)) {
      lbl = as.character(v_df$Label)
      ifelse(is.na(lbl) | lbl == '', v_name, lbl)
    } else {
      v_name
    }
    data.frame(name = v_name, Label = v_label, stringsAsFactors = FALSE)
  })

  v_bound = do.call(rbind, vertex_tables)
  if (nrow(v_bound) > 0L) {
    v_tbl = table(v_bound$name)
    v_counts = as.integer(v_tbl)
    u_names = names(v_tbl)
    valid_lbl = v_bound[!is.na(v_bound$Label) & v_bound$Label != '', , drop = FALSE]
    lbl_hit = match(u_names, valid_lbl$name)
    u_labels = ifelse(!is.na(lbl_hit), valid_lbl$Label[lbl_hit], u_names)
    all_vertices = data.frame(
      name = u_names,
      Label = u_labels,
      NetworkCount = v_counts,
      stringsAsFactors = FALSE
    )
  } else {
    all_vertices = data.frame(
      name = character(0),
      Label = character(0),
      NetworkCount = integer(0),
      stringsAsFactors = FALSE
    )
  }

  edge_tables = lapply(graphs, function(g) {
    e_df = igraph::as_data_frame(g, what = 'edges')
    if (nrow(e_df) == 0L) {
      return(NULL)
    }
    e_df$from = as.character(e_df$from)
    e_df$to = as.character(e_df$to)
    if ('Weight' %in% names(e_df)) {
      e_df$Weight = suppressWarnings(as.numeric(e_df$Weight))
    }
    if ('CohesionEdge' %in% names(e_df)) {
      e_df$CohesionEdge = suppressWarnings(as.numeric(e_df$CohesionEdge))
    }
    if ('IF' %in% names(e_df)) {
      e_df$IF = suppressWarnings(as.numeric(e_df$IF))
    }
    e_df
  })
  edge_tables = Filter(Negate(is.null), edge_tables)

  if (length(edge_tables) > 0L) {
    all_edges = .rbind_fill(edge_tables)
    other_cols = setdiff(names(all_edges), c('from', 'to'))
    all_edges = all_edges[, c('from', 'to', other_cols), drop = FALSE]

    if (mode %in% c('sum', 'mean', 'max')) {
      if (!('Weight' %in% names(all_edges))) {
        all_edges$Weight = 1
      } else {
        all_edges$Weight = as.numeric(all_edges$Weight)
        all_edges$Weight[is.na(all_edges$Weight)] = 1
      }
    }

    if ('CohesionEdge' %in% names(all_edges)) {
      all_edges$CohesionEdge = as.numeric(all_edges$CohesionEdge)
      all_edges$CohesionEdge[is.na(all_edges$CohesionEdge)] = 0
    }

    if ('IF' %in% names(all_edges)) {
      all_edges$IF = as.numeric(all_edges$IF)
    }

    all_edges$Type = ifelse(is_directed, 'Directed', 'Undirected')

    G = igraph::graph_from_data_frame(
      d = all_edges,
      directed = is_directed,
      vertices = all_vertices
    )
  } else {
    G = igraph::make_empty_graph(n = 0, directed = is_directed)
    if (nrow(all_vertices) > 0L) {
      G = igraph::add_vertices(
        G,
        nrow(all_vertices),
        name = all_vertices$name,
        Label = all_vertices$Label,
        NetworkCount = all_vertices$NetworkCount
      )
    }
  }

  build_attr_comb = function(graph_obj, weight_rule = NULL) {
    e_attrs = igraph::edge_attr_names(graph_obj)
    if (length(e_attrs) == 0L) {
      return(list())
    }
    comb = stats::setNames(vector('list', length(e_attrs)), e_attrs)
    for (nm in e_attrs) {
      if (!is.null(weight_rule) && nm == 'Weight') {
        comb[[nm]] = weight_rule
      } else if (nm == 'CohesionEdge') {
        comb[[nm]] = 'min'
      } else if (nm == 'IF') {
        comb[[nm]] = function(x) {
          if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
        }
      } else {
        comb[[nm]] = 'first'
      }
    }
    comb
  }

  if (mode == 'keep') {
    if (isTRUE(remove_loops)) {
      G = igraph::simplify(G, remove.multiple = FALSE, remove.loops = TRUE)
    }
  } else if (mode == 'remove') {
    if ('Weight' %in% igraph::edge_attr_names(G)) {
      G = igraph::delete_edge_attr(G, 'Weight')
    }
    attr_comb = build_attr_comb(G, weight_rule = NULL)
    G = igraph::simplify(
      G,
      remove.multiple = TRUE,
      remove.loops = isTRUE(remove_loops),
      edge.attr.comb = attr_comb
    )
  } else {
    attr_comb = build_attr_comb(G, weight_rule = mode)
    G = igraph::simplify(
      G,
      remove.multiple = TRUE,
      remove.loops = isTRUE(remove_loops),
      edge.attr.comb = attr_comb
    )
  }

  G
}

network_to_xlsx_tables = function(G) {
  if (igraph::vcount(G) > 0L) {
    v_ids = as.character(igraph::V(G)$name)
    v_labels = igraph::vertex_attr(G, 'Label')
    if (is.null(v_labels)) {
      v_labels = v_ids
    } else {
      v_labels = as.character(v_labels)
      v_labels = ifelse(is.na(v_labels) | v_labels == '', v_ids, v_labels)
    }
    vertices = data.frame(Id = v_ids, Label = v_labels, stringsAsFactors = FALSE)
    net_counts = igraph::vertex_attr(G, 'NetworkCount')
    if (!is.null(net_counts)) {
      vertices$NetworkCount = as.integer(net_counts)
    }
  } else {
    vertices = data.frame(Id = character(0), Label = character(0), stringsAsFactors = FALSE)
  }

  edge_type_label = ifelse(igraph::is_directed(G), 'Directed', 'Undirected')

  if (igraph::ecount(G) > 0L) {
    edges = igraph::as_data_frame(G, what = 'edges')
    names(edges)[names(edges) == 'from'] = 'Source'
    names(edges)[names(edges) == 'to'] = 'Target'
    edges$Type = edge_type_label

    if ('CohesionEdge' %in% names(edges)) {
      edges$CohesionEdge = as.numeric(edges$CohesionEdge)
    }

    preferred = intersect(c('Source', 'Target', 'Type', 'CohesionEdge', 'Weight', 'IF'), names(edges))
    others = setdiff(names(edges), preferred)
    edges = edges[, c(preferred, others), drop = FALSE]
  } else {
    edges = data.frame(
      Source = character(0),
      Target = character(0),
      Type = character(0),
      stringsAsFactors = FALSE
    )
  }

  list(Vertices = vertices, Edges = edges)
}
