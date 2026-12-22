# Vectorized lexical cohesion indices (Global, Local, Pairwise)
# Backwards-compatible: accepts either lists of igraph objects or lists of character vectors

.extract_vertex_sets = function(items) {
  lapply(items, function(x) {
    if (igraph::is_igraph(x)) {
      as.character(igraph::V(x)$name)
    } else {
      as.character(x)
    }
  })
}

.prepare_nyms_index = function(vertex_sets, nyms_network, extra_sets = NULL) {
  all_vocab = unlist(vertex_sets, use.names = FALSE)
  if (!is.null(extra_sets)) {
    all_vocab = c(all_vocab, unlist(extra_sets, use.names = FALSE))
  }
  vocab = unique(all_vocab[!is.na(all_vocab)])
  K = length(vocab)

  seg_idx = lapply(vertex_sets, function(vs) {
    idx = match(vs, vocab)
    unique(idx[!is.na(idx)])
  })

  extra_idx = if (!is.null(extra_sets)) {
    lapply(extra_sets, function(vs) {
      idx = match(vs, vocab)
      unique(idx[!is.na(idx)])
    })
  } else {
    NULL
  }

  u = integer(0)
  v = integer(0)

  if (K >= 2L && !is.null(nyms_network) && igraph::ecount(nyms_network) > 0L) {
    nyms_names = attr(nyms_network, 'vertex_names')
    if (is.null(nyms_names)) {
      nyms_names = as.character(igraph::V(nyms_network)$name)
    }
    common_nyms = match(vocab, nyms_names)
    common_nyms = common_nyms[!is.na(common_nyms)]

    if (length(common_nyms) >= 2L) {
      nyms_sub = igraph::induced_subgraph(nyms_network, common_nyms)
      nyms_sub = igraph::simplify(nyms_sub, remove.multiple = FALSE, remove.loops = TRUE)
      if (igraph::ecount(nyms_sub) > 0L) {
        edge_mat = igraph::ends(nyms_sub, igraph::E(nyms_sub), names = TRUE)
        u_raw = match(edge_mat[, 1L], vocab)
        v_raw = match(edge_mat[, 2L], vocab)
        valid = !is.na(u_raw) & !is.na(v_raw) & u_raw != v_raw
        u = u_raw[valid]
        v = v_raw[valid]
      }
    }
  }

  list(vocab = vocab, K = K, seg_idx = seg_idx, extra_idx = extra_idx, u = u, v = v)
}

calculate_global_cohesion = function(segments, G_next = NULL, nyms_network) {
  n_segs = length(segments)
  if (n_segs == 0L) {
    return(data.frame(
      segment = integer(0),
      index = character(0),
      v = numeric(0),
      e = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  seg_sets = .extract_vertex_sets(segments)
  g_next_sets = if (!is.null(G_next)) .extract_vertex_sets(G_next) else NULL
  prep = .prepare_nyms_index(seg_sets, nyms_network, extra_sets = g_next_sets)

  v_out = numeric(n_segs)
  e_out = numeric(n_segs)
  K = prep$K
  eu = prep$u
  ev = prep$v
  has_edges = length(eu) > 0L

  if (n_segs >= 2L && K > 0L) {
    if (is.null(g_next_sets)) {
      in_prev = logical(K)
      in_prev[prep$seg_idx[[1L]]] = TRUE
      n_prev = sum(in_prev)

      for (s in 2L:n_segs) {
        s_idx = prep$seg_idx[[s]]
        n_s = length(s_idx)

        if (n_s == 0L || n_prev == 0L) {
          v_out[s] = if (n_s == 0L) 1 else 0
          e_out[s] = 0
        } else {
          r = sum(in_prev[s_idx])
          if (r == n_s || r == n_prev) {
            v_out[s] = 1
            e_out[s] = 0
          } else {
            m = 0
            if (has_edges) {
              in_curr = logical(K)
              in_curr[s_idx] = TRUE
              only_curr = in_curr & !in_prev
              only_prev = in_prev & !in_curr
              m = sum((only_prev[eu] & only_curr[ev]) | (only_prev[ev] & only_curr[eu]))
            }
            v_out[s] = r / n_s
            e_out[s] = m / ((n_s - r) * (n_prev - r))
          }
        }

        if (n_s > 0L) {
          in_prev[s_idx] = TRUE
          n_prev = sum(in_prev)
        }
      }
    } else {
      for (s in 2L:n_segs) {
        s_idx = prep$seg_idx[[s]]
        p_idx = prep$extra_idx[[s - 1L]]
        n_s = length(s_idx)
        n_prev = length(p_idx)

        if (n_s == 0L || n_prev == 0L) {
          v_out[s] = if (n_s == 0L) 1 else 0
          e_out[s] = 0
        } else {
          in_prev = logical(K)
          in_prev[p_idx] = TRUE
          r = sum(in_prev[s_idx])
          if (r == n_s || r == n_prev) {
            v_out[s] = 1
            e_out[s] = 0
          } else {
            m = 0
            if (has_edges) {
              in_curr = logical(K)
              in_curr[s_idx] = TRUE
              only_curr = in_curr & !in_prev
              only_prev = in_prev & !in_curr
              m = sum((only_prev[eu] & only_curr[ev]) | (only_prev[ev] & only_curr[eu]))
            }
            v_out[s] = r / n_s
            e_out[s] = m / ((n_s - r) * (n_prev - r))
          }
        }
      }
    }
  }

  data.frame(
    segment = seq_len(n_segs),
    index = rep.int('global', n_segs),
    v = v_out,
    e = e_out,
    stringsAsFactors = FALSE
  )
}

calculate_local_cohesion = function(segments, nyms_network) {
  n_segs = length(segments)
  if (n_segs == 0L) {
    return(data.frame(
      segment = integer(0),
      index = character(0),
      v = numeric(0),
      e = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  seg_sets = .extract_vertex_sets(segments)
  prep = .prepare_nyms_index(seg_sets, nyms_network)

  v_out = numeric(n_segs)
  e_out = numeric(n_segs)
  K = prep$K
  eu = prep$u
  ev = prep$v
  has_edges = length(eu) > 0L

  if (n_segs >= 2L && K > 0L) {
    for (s in 2L:n_segs) {
      s_idx = prep$seg_idx[[s]]
      p_idx = prep$seg_idx[[s - 1L]]
      n_s = length(s_idx)
      n_prev = length(p_idx)

      if (n_s == 0L || n_prev == 0L) {
        v_out[s] = if (n_s == 0L) 1 else 0
        e_out[s] = 0
      } else {
        in_prev = logical(K)
        in_prev[p_idx] = TRUE
        r = sum(in_prev[s_idx])
        if (r == n_s || r == n_prev) {
          v_out[s] = 1
          e_out[s] = 0
        } else {
          m = 0
          if (has_edges) {
            in_curr = logical(K)
            in_curr[s_idx] = TRUE
            only_curr = in_curr & !in_prev
            only_prev = in_prev & !in_curr
            m = sum((only_prev[eu] & only_curr[ev]) | (only_prev[ev] & only_curr[eu]))
          }
          v_out[s] = r / n_s
          e_out[s] = m / ((n_s - r) * (n_prev - r))
        }
      }
    }
  }

  data.frame(
    segment = seq_len(n_segs),
    index = rep.int('local', n_segs),
    v = v_out,
    e = e_out,
    stringsAsFactors = FALSE
  )
}

calculate_pairwise_cohesion = function(segments, nyms_network) {
  n_segs = length(segments)
  if (n_segs == 0L) {
    return(data.frame(
      segment = integer(0),
      index = character(0),
      v = numeric(0),
      e = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  seg_sets = .extract_vertex_sets(segments)
  prep = .prepare_nyms_index(seg_sets, nyms_network)
  K = prep$K

  if (n_segs == 1L || K == 0L) {
    return(data.frame(
      segment = seq_len(n_segs),
      index = rep.int('pairwise', n_segs),
      v = numeric(n_segs),
      e = numeric(n_segs),
      stringsAsFactors = FALSE
    ))
  }

  # Binary segment x vertex matrix (S x K)
  row_idx = rep.int(seq_len(n_segs), lengths(prep$seg_idx))
  col_idx = unlist(prep$seg_idx, use.names = FALSE)
  X = matrix(0, nrow = n_segs, ncol = K)
  if (length(col_idx) > 0L) {
    X[cbind(row_idx, col_idx)] = 1
  }

  n_vec = rowSums(X)
  R = tcrossprod(X)

  # Semantic edge count matrix M (S x S) computed in edge chunks via BLAS
  M = matrix(0, nrow = n_segs, ncol = n_segs)
  n_edges = length(prep$u)
  if (n_edges > 0L) {
    chunk_size = 2000L
    for (start_i in seq.int(1L, n_edges, by = chunk_size)) {
      end_i = min(start_i + chunk_size - 1L, n_edges)
      eu = prep$u[start_i:end_i]
      ev = prep$v[start_i:end_i]
      Xu = X[, eu, drop = FALSE]
      Xv = X[, ev, drop = FALSE]
      U = Xu * (1 - Xv)
      V = Xv * (1 - Xu)
      UVt = tcrossprod(U, V)
      M = M + UVt + t(UVt)
    }
  }

  # Upper triangle (i < j) matching original convention: r / n_i
  n_i_mat = matrix(n_vec, nrow = n_segs, ncol = n_segs, byrow = FALSE)
  n_j_mat = matrix(n_vec, nrow = n_segs, ncol = n_segs, byrow = TRUE)
  upper = upper.tri(R)

  v_mat = matrix(0, nrow = n_segs, ncol = n_segs)
  e_mat = matrix(0, nrow = n_segs, ncol = n_segs)

  r_u = R[upper]
  ni_u = n_i_mat[upper]
  nj_u = n_j_mat[upper]
  m_u = M[upper]

  eq_flag = (r_u == ni_u) | (r_u == nj_u)
  v_mat[upper] = ifelse(eq_flag, 1, r_u / ni_u)
  e_mat[upper] = ifelse(eq_flag, 0, m_u / ((ni_u - r_u) * (nj_u - r_u)))

  v_sym = v_mat + t(v_mat)
  e_sym = e_mat + t(e_mat)

  data.frame(
    segment = seq_len(n_segs),
    index = rep.int('pairwise', n_segs),
    v = rowMeans(v_sym),
    e = rowMeans(e_sym),
    stringsAsFactors = FALSE
  )
}
