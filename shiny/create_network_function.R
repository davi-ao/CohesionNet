.nyms_cache = new.env(parent = emptyenv())

load_nyms_network = function(vertex_type) {
  vertex_key = as.character(vertex_type)
  cache_key = if (vertex_key == '4') 'stems' else 'lemmas'
  if (exists(cache_key, envir = .nyms_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .nyms_cache, inherits = FALSE))
  }

  nyms_path = if (cache_key == 'stems') {
    './english_nyms_stems.net'
  } else {
    './english_nyms_lemmas.net'
  }

  g = igraph::read_graph(nyms_path, 'pajek')
  attr(g, 'vertex_names') = igraph::V(g)$name
  assign(cache_key, g, envir = .nyms_cache)
  g
}

.build_segment_index = function(G) {
  seg_strs = igraph::V(G)$segments
  if (length(seg_strs) == 0L || is.null(seg_strs)) {
    return(list(seg_ids = numeric(0), v_by_seg = list()))
  }

  cleaned = gsub('[<\\[\\]>]', '', seg_strs)
  split_list = strsplit(cleaned, ',', fixed = TRUE)
  lens = lengths(split_list)
  if (sum(lens) == 0L) {
    return(list(seg_ids = numeric(0), v_by_seg = list()))
  }

  v_idx = rep.int(seq_along(seg_strs), lens)
  raw_ids = unlist(split_list, use.names = FALSE)
  num_ids = suppressWarnings(as.numeric(raw_ids))
  valid = !is.na(num_ids)
  if (!any(valid)) {
    return(list(seg_ids = numeric(0), v_by_seg = list()))
  }

  v_idx = v_idx[valid]
  num_ids = num_ids[valid]
  seg_ids = sort(unique(num_ids))
  v_by_seg = split(v_idx, factor(num_ids, levels = seg_ids))
  v_by_seg = lapply(v_by_seg, unique)
  list(seg_ids = seg_ids, v_by_seg = unname(v_by_seg))
}

extract_segment_names = function(G) {
  idx = .build_segment_index(G)
  if (length(idx$v_by_seg) == 0L) {
    return(list())
  }
  v_names = as.character(igraph::V(G)$name)
  lapply(idx$v_by_seg, function(vs) v_names[vs])
}

extract_segments = function(G) {
  idx = .build_segment_index(G)
  if (length(idx$v_by_seg) == 0L) {
    return(list())
  }
  has_cohesion_attr = 'cohesion_edge' %in% igraph::edge_attr_names(G)
  lapply(idx$v_by_seg, function(vs) {
    g_seg = igraph::induced_subgraph(G, vs)
    if (has_cohesion_attr) {
      g_seg = igraph::delete_edge_attr(g_seg, 'cohesion_edge')
    }
    g_seg
  })
}

extract_G_next = function(G, segments) {
  if (length(segments) == 0L) {
    return(list())
  }
  accumulated_v = character(0)
  lapply(seq_along(segments), function(s) {
    seg_item = segments[[s]]
    seg_names = if (igraph::is_igraph(seg_item)) {
      as.character(igraph::V(seg_item)$name)
    } else {
      as.character(seg_item)
    }
    accumulated_v <<- union(accumulated_v, seg_names)
    igraph::induced_subgraph(G, accumulated_v)
  })
}

create_network = function(
    parsed_text,
    lexical,
    vertex_type,
    edge_type,
    add_weights,
    incidence_fidelity,
    compute_segments = TRUE,
    compute_G_next = TRUE,
    nyms = NULL) {
  if (is.null(nyms)) {
    nyms = load_nyms_network(vertex_type)
  }

  vertex_key = as.character(vertex_type)
  edge_key = as.character(edge_type)

  pt = as.data.frame(parsed_text, stringsAsFactors = FALSE)

  if (isTRUE(lexical)) {
    pt = pt[pt$upos %in% c('ADJ', 'ADV', 'NOUN', 'NUM', 'PROPN', 'VERB'), , drop = FALSE]
  }

  vertex_col = switch(
    vertex_key,
    '1' = 'token',
    '2' = 'word',
    '3' = 'lemma',
    '4' = 'stem',
    stop(sprintf('Unsupported vertex_type: "%s".', vertex_key))
  )

  if (vertex_key != '1') {
    pt = pt[pt$upos != 'PUNCT', , drop = FALSE]
  }

  if (nrow(pt) == 0L) {
    stop('No edges could be generated from the text with the selected settings.')
  }

  pt$vertex = as.character(pt[[vertex_col]])
  keep_idx = !duplicated(pt[, c('segment_id', 'vertex'), drop = FALSE])
  pt = pt[keep_idx, c('segment_id', 'vertex', 'token_id', 'head_token_id'), drop = FALSE]

  # Build edge_list according to segment representation
  if (edge_key == '1') { # line
    seg_factor = factor(pt$segment_id, levels = unique(pt$segment_id))
    grouped_v = split(pt$vertex, seg_factor)
    grouped_s = split(pt$segment_id, seg_factor)

    src_list = vector('list', length(grouped_v))
    tgt_list = vector('list', length(grouped_v))
    sid_list = vector('list', length(grouped_v))

    for (i in seq_along(grouped_v)) {
      vs = grouped_v[[i]]
      k = length(vs)
      if (k >= 2L) {
        s_vec = vs[-k]
        t_vec = vs[-1L]
        ok = !is.na(s_vec) & !is.na(t_vec) & s_vec != '' & t_vec != ''
        if (any(ok)) {
          src_list[[i]] = s_vec[ok]
          tgt_list[[i]] = t_vec[ok]
          sid_list[[i]] = rep.int(grouped_s[[i]][1L], sum(ok))
        }
      }
    }

    edge_list = data.frame(
      segment_id = unlist(sid_list, use.names = FALSE),
      Source = unlist(src_list, use.names = FALSE),
      Target = unlist(tgt_list, use.names = FALSE),
      stringsAsFactors = FALSE
    )
  } else if (edge_key == '2') { # clique
    seg_factor = factor(pt$segment_id, levels = unique(pt$segment_id))
    grouped_v = split(pt$vertex, seg_factor)
    grouped_s = split(pt$segment_id, seg_factor)

    src_list = vector('list', length(grouped_v))
    tgt_list = vector('list', length(grouped_v))
    sid_list = vector('list', length(grouped_v))

    for (i in seq_along(grouped_v)) {
      vs = grouped_v[[i]]
      vs = unique(vs[!is.na(vs) & vs != ''])
      k = length(vs)
      if (k >= 2L) {
        pairs = utils::combn(vs, 2L)
        src_list[[i]] = pairs[1L, ]
        tgt_list[[i]] = pairs[2L, ]
        sid_list[[i]] = rep.int(grouped_s[[i]][1L], ncol(pairs))
      }
    }

    edge_list = data.frame(
      segment_id = unlist(sid_list, use.names = FALSE),
      Source = unlist(src_list, use.names = FALSE),
      Target = unlist(tgt_list, use.names = FALSE),
      stringsAsFactors = FALSE
    )
  } else if (edge_key == '3') { # dependency-based
    v_key = paste(pt$segment_id, pt$head_token_id, sep = '\r')
    d_key = paste(pt$segment_id, pt$token_id, sep = '\r')
    hit = match(v_key, d_key)
    ok = !is.na(hit) &
      !is.na(pt$vertex) & pt$vertex != '' &
      !is.na(pt$vertex[hit]) & pt$vertex[hit] != ''

    edge_list = data.frame(
      segment_id = pt$segment_id[ok],
      Source = pt$vertex[ok],
      Target = pt$vertex[hit[ok]],
      stringsAsFactors = FALSE
    )
  } else {
    stop(sprintf('Unsupported edge_type: "%s".', edge_key))
  }

  if (is.null(edge_list) || nrow(edge_list) == 0L) {
    stop('No edges could be generated from the text with the selected settings.')
  }

  G = igraph::graph_from_edgelist(
    cbind(edge_list$Source, edge_list$Target),
    directed = FALSE
  )

  if (isTRUE(add_weights)) {
    igraph::E(G)$Weight = 1
    G = igraph::simplify(G, edge.attr.comb = list(Weight = 'sum'))
  } else {
    G = igraph::simplify(G)
  }

  G = igraph::set_edge_attr(G, 'cohesion_edge', value = FALSE)

  # Batch-add missing cohesion edges from -nyms network
  g_names = as.character(igraph::V(G)$name)
  nyms_names = attr(nyms, 'vertex_names')
  if (is.null(nyms_names)) {
    nyms_names = as.character(igraph::V(nyms)$name)
  }
  common_idx = match(g_names, nyms_names)
  common_idx = common_idx[!is.na(common_idx)]
  if (length(common_idx) >= 2L) {
    nyms_sub = igraph::induced_subgraph(nyms, common_idx)
    nyms_sub = igraph::simplify(nyms_sub, remove.multiple = TRUE, remove.loops = TRUE)
    if (igraph::ecount(nyms_sub) > 0L) {
      nyms_sub_edges = igraph::ends(nyms_sub, igraph::E(nyms_sub), names = TRUE)
      flat_edges = as.vector(t(nyms_sub_edges))
      existing_ids = igraph::get_edge_ids(G, flat_edges, directed = FALSE, error = FALSE)
      missing = which(existing_ids == 0L)
      if (length(missing) > 0L) {
        edges_to_add = as.vector(t(nyms_sub_edges[missing, , drop = FALSE]))
        G = igraph::add_edges(G, edges_to_add, cohesion_edge = TRUE)
      }
    }
  }

  # Vectorized Incidence-Fidelity (IF) via binary incidence matrix
  if (isTRUE(incidence_fidelity)) {
    pt_valid = pt[!is.na(pt$vertex) & pt$vertex != '', c('segment_id', 'vertex'), drop = FALSE]
    seg_groups = split(pt_valid$vertex, factor(pt_valid$segment_id, levels = unique(pt_valid$segment_id)))
    seg_groups = lapply(seg_groups, unique)
    seg_groups = seg_groups[lengths(seg_groups) >= 2L]
    n_cooc_segs = length(seg_groups)

    e_ends = igraph::ends(G, igraph::E(G), names = TRUE)
    n_edges = nrow(e_ends)

    if (n_cooc_segs > 0L && n_edges > 0L) {
      b_vocab = unique(unlist(seg_groups, use.names = FALSE))
      row_idx = rep.int(seq_len(n_cooc_segs), lengths(seg_groups))
      col_idx = match(unlist(seg_groups, use.names = FALSE), b_vocab)
      B = matrix(0, nrow = n_cooc_segs, ncol = length(b_vocab))
      B[cbind(row_idx, col_idx)] = 1

      cooc_mat = crossprod(B)
      deg_v = colSums(B)

      ia = match(e_ends[, 1L], b_vocab)
      ib = match(e_ends[, 2L], b_vocab)

      a_and_b = numeric(n_edges)
      a_or_b = numeric(n_edges)

      both_valid = !is.na(ia) & !is.na(ib)
      if (any(both_valid)) {
        idx_bv = which(both_valid)
        diff_v = ia[idx_bv] != ib[idx_bv]
        if (any(diff_v)) {
          idx_diff = idx_bv[diff_v]
          a_and_b[idx_diff] = cooc_mat[cbind(ia[idx_diff], ib[idx_diff])]
        }
        a_or_b[idx_bv] = deg_v[ia[idx_bv]] + deg_v[ib[idx_bv]] - ifelse(diff_v, a_and_b[idx_bv], deg_v[ia[idx_bv]])
      }

      only_a = !is.na(ia) & is.na(ib)
      if (any(only_a)) {
        a_or_b[only_a] = deg_v[ia[only_a]]
      }

      only_b = is.na(ia) & !is.na(ib)
      if (any(only_b)) {
        a_or_b[only_b] = deg_v[ib[only_b]]
      }

      if_vals = ifelse(a_or_b > 0, (a_and_b^2) / (n_cooc_segs * a_or_b), 0)
    } else {
      if_vals = numeric(n_edges)
    }

    igraph::E(G)$IF = if_vals
  }

  # Assign vertex id and segments attribute in Base R
  ord = order(edge_list$segment_id)
  all_names = c(edge_list$Source[ord], edge_list$Target[ord])
  all_sids = c(edge_list$segment_id[ord], edge_list$segment_id[ord])
  ok_seg = !is.na(all_sids)
  seg_map = split(all_sids[ok_seg], all_names[ok_seg])
  seg_strings = vapply(seg_map, function(sids) {
    paste0('<[', paste(unique(sids), collapse = ','), ']>')
  }, character(1))

  g_names = as.character(igraph::V(G)$name)
  igraph::V(G)$id = g_names
  igraph::V(G)$segments = unname(seg_strings[g_names])

  segments = if (isTRUE(compute_segments) || isTRUE(compute_G_next)) {
    extract_segments(G)
  } else {
    NULL
  }
  G_next = if (isTRUE(compute_G_next)) {
    extract_G_next(G, segments)
  } else {
    NULL
  }

  list(network = G, segments = segments, G_next = G_next)
}
