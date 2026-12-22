# ------------------------------------------------------------------------------
# Analyze indices of textual cohesion of an English text using semantic networks
# of cliques with a Shiny GUI
#
# Authors: Davi Alves Oliveira and Hernane Borges de Barros Pereira
#
# Last update: December 22, 2026
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# Install the necessary packages
# install.packages('shiny')
# install.packages('udpipe')
# install.packages('SnowballC')
# install.packages('openxlsx')
# install.packages('bslib')
# install.packages('DT')
# install.packages('igraph')

# Load the necessary packages --------------------------------------------------
library(shiny)
library(udpipe)
library(SnowballC)
library(openxlsx)
library(bslib)
library(DT)
library(igraph)

# Load local dependencies ------------------------------------------------------
# Lightweight UI and file I/O helpers
source('ui_helpers.R')
# Cohesion functions
source('cohesion_indices_functions.R')
# Udpipe parsing function
source('udpipe_parsing_function.R')
# Create network function
source('create_network_function.R')
# Join networks functions
source('join_networks_function.R')
# Network visualization functions
source('visualize_network_function.R')

################################################################################
# SHINY CODE                                                                   #
################################################################################
# Define UI --------------------------------------------------------------------

ui = page_sidebar(
  ui_helpers_head(),
  tags$head(
    tags$style(HTML("
      .step-status {
        font-size: 0.85em;
        margin-top: 0.35rem;
      }
      .step-stale {
        font-size: 0.82em;
        color: #856404;
        background-color: #fff3cd;
        border: 1px solid #ffeeba;
        border-radius: 0.25rem;
        padding: 0.35rem 0.5rem;
        margin-top: 0.5rem;
      }
      .index-row {
        display: grid;
        grid-template-columns: 1fr 1.25rem 5.5rem;
        align-items: center;
        gap: 0.4rem;
        margin-bottom: 0.5rem;
      }
      .index-info-slot {
        display: flex;
        align-items: center;
        justify-content: center;
      }
      .index-status-slot {
        text-align: right;
        white-space: nowrap;
      }
      .greek-icon {
        display: inline-block;
        width: 1.15em;
        font-family: Georgia, 'Times New Roman', serif;
        font-style: italic;
        font-weight: 700;
        font-size: 1.05em;
        margin-right: 0.35rem;
        text-align: center;
      }
      .network-tables-block {
        display: flow-root;
        position: relative;
        margin-bottom: 1.5rem;
      }
      .network-tables-block .tab-content,
      .network-tables-block .tab-pane.active,
      .network-tables-block .datatables,
      .network-tables-block .dataTables_wrapper {
        display: flow-root !important;
        flex: none !important;
        height: auto !important;
        min-height: 0 !important;
        max-height: none !important;
      }
      .network-viz-block {
        display: flow-root;
        position: relative;
        clear: both;
        margin-top: 1rem;
      }
    "))
  ),
  page_spinner_ui(),
  title = div(
    class = 'd-flex align-items-center gap-4',
    h1('CohesionNet', class = 'bslib-page-title navbar-brand'),
    navset_underline(
      nav_menu(
        'Tools',
        nav_item(
          actionLink('join_networks', 'Join networks')
        )
      )
    )
  ),
  window_title = 'CohesionNet 3.7.0',
  sidebar = sidebar(
    width = '420px',
    accordion(
      id = 'workflow_steps',
      open = 'step1',
      multiple = TRUE,
      accordion_panel(
        title = 'Step 1: Load & Process Texts',
        value = 'step1',
        fileInput(
          'file',
          label = 'Select text files (.txt)',
          multiple = TRUE,
          accept = c('text/plain', '.txt')
        ),
        selectInput(
          'language',
          label = span(
            'Language',
            tooltip(
              icon('info-circle'),
              'Edge cohesion indices are correct only for English'
            )
          ),
          choices = list(
            'English' = 1,
            'Portuguese' = 2,
            'Spanish' = 3
          ),
          selected = 1
        ),
        disabled_el(
          actionButton(
            'process_texts',
            label = 'Process texts',
            icon = icon('play'),
            class = 'btn-primary w-100'
          )
        ),
        uiOutput('step1_status')
      ),
      accordion_panel(
        title = 'Step 2: Build Networks',
        value = 'step2',
        uiOutput('step2_hint'),
        selectInput(
          'vertex_type',
          label = 'Vertex definition',
          choices = list(
            'token' = 1,
            'word' = 2,
            'lemma' = 3,
            'stem' = 4
          ),
          selected = 4
        ),
        checkboxInput('lexical', 'Keep only lexical tokens', TRUE),
        selectInput(
          'edge_type',
          label = 'Segment representation',
          choices = list(
            'line' = 1,
            'clique' = 2,
            'dependency-based' = 3
          ),
          selected = 3
        ),
        checkboxInput('weights', 'Sum multiple edges', FALSE),
        checkboxInput('incidence_fidelity', 'Calculate Incidence-Fidelity (IF)', FALSE),
        disabled_el(
          actionButton(
            'build_networks',
            label = 'Build networks',
            icon = icon('diagram-project'),
            class = 'btn-primary w-100'
          )
        ),
        uiOutput('step2_status')
      ),
      accordion_panel(
        title = 'Step 3: Cohesion Indices',
        value = 'step3',
        uiOutput('step3_hint'),
        div(
          class = 'index-row',
          disabled_el(
            actionButton(
              'calc_global',
              label = span(
                span(class = 'greek-icon', HTML('&theta;')),
                'Global cohesion'
              ),
              class = 'btn-outline-primary btn-sm w-100'
            )
          ),
          span(class = 'index-info-slot'),
          span(class = 'index-status-slot', uiOutput('status_global', inline = TRUE))
        ),
        div(
          class = 'index-row',
          disabled_el(
            actionButton(
              'calc_local',
              label = span(
                span(class = 'greek-icon', HTML('&lambda;')),
                'Local cohesion'
              ),
              class = 'btn-outline-primary btn-sm w-100'
            )
          ),
          span(class = 'index-info-slot'),
          span(class = 'index-status-slot', uiOutput('status_local', inline = TRUE))
        ),
        div(
          class = 'index-row',
          disabled_el(
            actionButton(
              'calc_pairwise',
              label = span(
                span(class = 'greek-icon', HTML('&rho;')),
                'Pairwise cohesion'
              ),
              class = 'btn-outline-primary btn-sm w-100'
            )
          ),
          span(
            class = 'index-info-slot',
            tooltip(
              span(
                icon('info-circle'),
                class = 'text-muted',
                style = 'cursor: help;',
                tabindex = '0'
              ),
              'Compares all segment pairs; may take longer for long texts.'
            )
          ),
          span(class = 'index-status-slot', uiOutput('status_pairwise', inline = TRUE))
        ),
        disabled_el(
          actionButton(
            'calc_all_indices',
            label = 'Calculate all remaining',
            icon = icon('layer-group'),
            class = 'btn-primary w-100 mt-2'
          )
        )
      )
    ),
    hr(),
    actionButton(
      'reset',
      label = 'Start new analysis',
      icon = icon('rotate'),
      class = 'btn-outline-secondary w-100'
    )
  ),
  navset_card_tab(
    id = 'results',
    nav_panel(
      'Instructions',
      value = 'instructions',
      div(
        h5('Workflow overview'),
        p(
          'Analysis is organized into three independent stages. You can inspect
          and download the results immediately after completing each stage:'
        ),
        tags$ol(
          tags$li(
            tags$strong('Step 1 — Load & Process Texts: '),
            'Select one or more .txt files, choose their language, and click
            "Process texts" to run UDPipe tokenization, POS tagging,
            lemmatization, stemming, and dependency parsing. Once finished, you
            can inspect the corpus descriptives and parsed tokens and download
            the processed texts.'
          ),
          tags$li(
            tags$strong('Step 2 — Build Networks: '),
            'Configure vertex definition, lexical filtering, segment
            representation, edge weights, and Incidence-Fidelity (IF), then
            click "Build networks". You can inspect and download the networks
            and re-run this step with different settings without re-parsing the
            texts.'
          ),
          tags$li(
            tags$strong('Step 3 — Cohesion Indices: '),
            'Compute Global, Local, and/or Pairwise cohesion indices
            individually—or run all remaining indices at once—and download the
            results after any index finishes.'
          )
        ),
        hr(),
        h5('Input and parameter notes'),
        p('Click on the \'Browse...\' button to select at least one .txt file for
          analysis. Ensure each file contains a single text. Precision can be
          improved if [.:?!…] are used exclusively as sentence delimiters. You
          may replace any other uses of these characters with different ones;
          for instance replace decimal separators like in "1.5" with
          underscores, making it "1_5".'),
        p('Select the language of the texts. Currently, Spanish and Portuguese
          are limited to vertex cohesion indices.'),
        p('Select the vertex definition. The definition "token" includes all
          sets of characters delimited by a whitespace. The definition "word"
          includes all tokens except those identified as punctuation marks. The
          definition "lemma" includes only unique lemmatized words. The
          definition "stem" includes only unique stemmed lemmas.'),
        p('The option "Keep only lexical tokens" removes all tokens that are not
          identified as nouns, adjectives, verbs or adverbs.'),
        p('Select the segment representation. The "line" representation connects
          each consecutive token in a sentence. The "clique" representation
          connects every token in a sentence with each other. The
          "dependency-based" representation creates a tree of dependency
          relations for each sentence.'),
        p('The option "Sum multiple edges" adds weights to edges and the weights
          are the number of edge overlaps.'),
        p('The option "Calculate Incidence-Fidelity (IF)" adds weights to edges
          and the weights are the IF index (Teixeira', em('et al.,'), '2010).'),
        style = 'padding:1em'
      )
    ),
    nav_panel(
      'References',
      value = 'references',
      div(
        h5('Please, cite the following references when using this app:'),
        p('Oliveira, D. A., & Pereira, H. B. B. (2024a). CohesionNet
          (v3.3.3). Zenodo.',
          a('https://doi.org/10.5281/zenodo.11206286',
            href = 'https://doi.org/10.5281/zenodo.11206286')),
        p('Oliveira, D. A., & Pereira, H. B. B. (2024b). Modeling texts
          with networks: Comparing five approaches to sentence
          representation.', em('The European Physical Journal B,'),
          em('97,'), 'Article 77. ',
          a('https://doi.org/10.1140/epjb/s10051-024-00717-0',
            href = 'https://doi.org/10.1140/epjb/s10051-024-00717-0')),
        p('Oliveira, D. A., Senna, V., & Pereira, H. B. B. (2024a).
          CohesionNet: Software for network-based textual cohesion
          analysis.', em('Software Impacts,'), em('22,'),
          'Article 100712. ',
          a('https://doi.org/10.1016/j.simpa.2024.100712',
            href = 'https://doi.org/10.1016/j.simpa.2024.100712')),
        p('Oliveira, D. A., Senna, V., & Pereira, H. B. B. (2024b).
          Indices of textual cohesion by lexical repetition based on
          semantic networks of cliques. ',
          em('Expert Systems with Applications,'), em('237,'),
          'Article 121580. ',
          a('https://doi.org/10.1016/j.eswa.2023.121580',
            href = 'https://doi.org/10.1016/j.eswa.2023.121580')),
      ),
      div(),
      div(
        h5('Incidence-Fidelity is defined in:'),
        p('Teixeira, G. M., Aguiar, M. S. F., Carvalho, C. F., Dantas,
          D. R., Cunha, M. V., Morais, J. H. M., Pereira, H. B. B., &
          Miranda, J. G. V. (2010). Complex semantic networks. ',
          em('International Journal of Modern Physics C,'), em('21'),
          '(3), 333–347. ',
          a('https://doi.org/10.1142/S0129183110015142',
            href = 'https://doi.org/10.1142/S0129183110015142')),
      ),
      style = 'padding:1em'
    ),
    nav_panel(
      '1. Processed texts',
      value = 'tab_parsed',
      card_body(
        fillable = FALSE,
        class = 'overflow-auto',
        padding = '1em',
        uiOutput('parsed_summary_header'),
        h5('Corpus descriptives'),
        tableOutput('descriptives_overview'),
        hr(),
        selectInput(
          'selected_text_parsed',
          'Inspect parsed tokens for text:',
          choices = character(0)
        ),
        DT::DTOutput('parsed_tokens_table')
      )
    ),
    nav_panel(
      '2. Networks',
      value = 'tab_networks',
      card_body(
        fillable = FALSE,
        class = 'overflow-auto',
        padding = '1em',
        uiOutput('networks_summary_header'),
        h5('Networks overview'),
        tableOutput('networks_overview'),
        hr(),
        div(
          class = 'network-tables-block',
          selectInput(
            'selected_text_network',
            'Inspect network tables for text:',
            choices = character(0)
          ),
          navset_tab(
            nav_panel('Vertices', DT::DTOutput('network_vertices_table')),
            nav_panel('Edges', DT::DTOutput('network_edges_table'))
          )
        ),
        div(
          class = 'network-viz-block',
          hr(),
          h5('Network visualization'),
          div(
            class = 'row g-2 align-items-end',
            div(
              class = 'col-md-3',
              selectInput(
                'selected_text_viz',
                'Inspect network visualization for text:',
                choices = character(0),
                width = '100%'
              )
            ),
            div(
              class = 'col-md-3',
              selectInput(
                'viz_layout',
                'Layout',
                choices = list(
                  'Fruchterman-Reingold (force-directed)' = 'fr',
                  'DrL (community-focused)' = 'drl'
                ),
                selected = 'fr',
                width = '100%'
              )
            ),
            div(
              class = 'col-md-3',
              selectInput(
                'viz_labels',
                label = span(
                  'Vertex labels ',
                  tooltip(
                    icon('info-circle'),
                    'Hubs are defined as vertices with degree k >= mean(k) + 2*SD(k) (Rosario et al., 2015).'
                  )
                ),
                choices = list(
                  'None' = 'none',
                  'Hubs only (k >= mean + 2 SD)' = 'hubs',
                  'All vertices' = 'all'
                ),
                selected = 'none',
                width = '100%'
              )
            ),
            div(
              class = 'col-md-3',
              selectInput(
                'viz_dimensions',
                'Image size (300 DPI)',
                choices = list(
                  '16 cm x 9 cm' = '16x9',
                  '16 cm x 16 cm' = '16x16'
                ),
                selected = '16x9',
                width = '100%'
              )
            )
          ),
          div(
            class = 'd-flex flex-wrap align-items-end gap-3 mt-1',
            div(
              style = 'min-width: 170px;',
              selectInput(
                'viz_format',
                'Image format',
                choices = list(
                  'PNG (.png)' = 'png',
                  'SVG (.svg)' = 'svg'
                ),
                selected = 'png',
                width = '100%'
              )
            ),
            div(
              class = 'd-flex align-items-end gap-2',
              sliderInput(
                'viz_spread',
                label = span(
                  'Network spacing ',
                  tooltip(
                    icon('info-circle'),
                    'Expand (> 1) to increase spacing between vertices and improve label readability; contract (< 1) to compact the network.'
                  )
                ),
                min = 0.5,
                max = 3.0,
                value = 1.0,
                step = 0.1,
                width = '220px'
              ),
              div(
                class = 'btn-group mb-3',
                role = 'group',
                actionButton(
                  'viz_contract',
                  label = NULL,
                  icon = icon('minus'),
                  class = 'btn-outline-secondary btn-sm',
                  title = 'Contract network'
                ),
                actionButton(
                  'viz_spread_reset',
                  label = '1x',
                  class = 'btn-outline-secondary btn-sm',
                  title = 'Reset spacing'
                ),
                actionButton(
                  'viz_expand',
                  label = NULL,
                  icon = icon('plus'),
                  class = 'btn-outline-secondary btn-sm',
                  title = 'Expand network'
                )
              )
            ),
            div(
              class = 'mb-3',
              disabled_el(
                actionButton(
                  'viz_adjust_labels',
                  label = 'Adjust labels',
                  icon = icon('up-down-left-right'),
                  class = 'btn-outline-secondary',
                  title = 'Adjust vertex positions to prevent label overlaps'
                )
              )
            ),
            div(
              class = 'mb-3',
              disabled_el(
                downloadButton(
                  'download_network_viz',
                  'Download image',
                  icon = icon('download'),
                  class = 'btn-outline-primary'
                )
              )
            )
          ),
          uiOutput('network_viz_info'),
          uiOutput('network_viz_container')
        )
      )
    ),
    nav_panel(
      '3. Cohesion indices',
      value = 'tab_indices',
      card_body(
        fillable = FALSE,
        class = 'overflow-auto',
        padding = '1em',
        uiOutput('indices_summary_header'),
        selectInput(
          'selected_text_indices',
          'Inspect cohesion indices for text:',
          choices = character(0)
        ),
        h5('Mean values'),
        tableOutput('indices_means_table'),
        hr(),
        h5('Cohesion indices by segment'),
        DT::DTOutput('indices_detail_table')
      )
    ),
    nav_panel(
      'Error',
      value = 'error1',
      div(p('You must select at least one text file.'),
          style = 'padding:1em;color:red')
    ),
    nav_panel(
      'Error',
      value = 'error2',
      div(p('Invalid file: files must be plain texts.'),
          style = 'padding:1em;color:red')
    )
  ),
  div(
    class = 'd-flex flex-wrap gap-2 mt-2',
    disabled_el(
      downloadButton(
        'download_processed_texts',
        '1. Processed texts (.zip)',
        icon = icon('download')
      )
    ),
    disabled_el(
      downloadButton(
        'download_networks',
        '2. Networks (.zip)',
        icon = icon('download')
      )
    ),
    disabled_el(
      downloadButton(
        'download_results',
        '3. Cohesion indices (.zip)',
        icon = icon('download')
      )
    ),
    disabled_el(
      downloadButton(
        'download_everything',
        'All processed (.zip)',
        icon = icon('download'),
        class = 'btn-success'
      )
    )
  )
)

# Define server logic ----------------------------------------------------------
server = function(input, output, session) {
  nav_hide('results', 'error1')
  nav_hide('results', 'error2')
  nav_hide('results', 'tab_parsed')
  nav_hide('results', 'tab_networks')
  nav_hide('results', 'tab_indices')

  state = reactiveValues(
    files_valid = FALSE,
    file_names = NULL,
    file_paths = NULL,
    parsed_language = NULL,
    parsed_data = NULL,
    descriptives = NULL,
    descriptives_wide = NULL,
    networks = NULL,
    network_files = NULL,
    network_params = NULL,
    nyms = NULL,
    segment_names = NULL,
    segment_counts = NULL,
    indices = list(global = NULL, local = NULL, pairwise = NULL),
    times = list(parsing = NULL, network = NULL, global = NULL, local = NULL, pairwise = NULL)
  )

  # Non-reactive cache for computed visualization layouts and hub stats
  viz_cache = new.env(parent = emptyenv())
  viz_adjusted = reactiveVal(NULL)
  clear_viz_cache = function() {
    keys = ls(envir = viz_cache, all.names = TRUE)
    if (length(keys) > 0L) {
      rm(list = keys, envir = viz_cache)
    }
    viz_adjusted(NULL)
  }

  join_state = reactiveValues(
    files_valid = FALSE,
    file_names = NULL,
    file_paths = NULL,
    joined_graph = NULL,
    joined_tables = NULL,
    input_count = NULL,
    params = NULL,
    elapsed = NULL,
    error_msg = NULL
  )

  # Helper functions -----------------------------------------------------------
  format_time_s = function(t) {
    if (is.null(t) || is.na(t)) return('')
    if (t < 60) {
      sprintf('%.2fs', t)
    } else {
      mins = floor(t / 60)
      secs = t - mins * 60
      sprintf('%dmin %.1fs', mins, secs)
    }
  }

  has_any_index = function() {
    !is.null(state$indices$global) ||
      !is.null(state$indices$local) ||
      !is.null(state$indices$pairwise)
  }

  reset_indices_only = function() {
    state$indices = list(global = NULL, local = NULL, pairwise = NULL)
    state$times$global = NULL
    state$times$local = NULL
    state$times$pairwise = NULL
    disable_el(session, 'download_results')
    nav_hide('results', 'tab_indices')
  }

  reset_networks_and_indices = function() {
    state$networks = NULL
    state$network_files = NULL
    state$network_params = NULL
    state$nyms = NULL
    state$segment_names = NULL
    state$segment_counts = NULL
    state$times$network = NULL
    clear_viz_cache()
    reset_indices_only()
    disable_el(session, 'calc_global')
    disable_el(session, 'calc_local')
    disable_el(session, 'calc_pairwise')
    disable_el(session, 'calc_all_indices')
    disable_el(session, 'download_networks')
    disable_el(session, 'download_network_viz')
    disable_el(session, 'viz_adjust_labels')
    nav_hide('results', 'tab_networks')
  }

  sync_index_buttons = function() {
    if (is.null(state$networks)) {
      disable_el(session, 'calc_global')
      disable_el(session, 'calc_local')
      disable_el(session, 'calc_pairwise')
      disable_el(session, 'calc_all_indices')
      return(invisible(NULL))
    }

    if (is.null(state$indices$global)) enable_el(session, 'calc_global') else disable_el(session, 'calc_global')
    if (is.null(state$indices$local)) enable_el(session, 'calc_local') else disable_el(session, 'calc_local')
    if (is.null(state$indices$pairwise)) enable_el(session, 'calc_pairwise') else disable_el(session, 'calc_pairwise')

    if (is.null(state$indices$global) ||
        is.null(state$indices$local) ||
        is.null(state$indices$pairwise)) {
      enable_el(session, 'calc_all_indices')
    } else {
      disable_el(session, 'calc_all_indices')
    }
  }

  ensure_segment_names = function() {
    if (is.null(state$segment_names)) {
      state$segment_names = lapply(state$networks, function(x) {
        extract_segment_names(x$network)
      })
      state$segment_counts = vapply(state$segment_names, length, integer(1))
    }
    state$segment_names
  }

  get_combined_indices = function(text_idx) {
    parts = list()
    for (k in c('global', 'local', 'pairwise')) {
      if (!is.null(state$indices[[k]])) {
        parts[[length(parts) + 1L]] = state$indices[[k]][[text_idx]]
      }
    }
    if (length(parts) == 0L) return(NULL)
    do.call(rbind, parts)
  }

  run_single_index = function(kind) {
    if (is.null(state$networks) || !is.null(state$indices[[kind]])) {
      return(invisible(NULL))
    }

    start_time = Sys.time()
    seg_names_all = ensure_segment_names()

    nyms = state$nyms
    if (is.null(nyms)) {
      nyms = load_nyms_network(state$network_params$vertex_type)
      state$nyms = nyms
    }

    res = lapply(seq_along(state$networks), function(i) {
      raw_df = switch(
        kind,
        'global' = calculate_global_cohesion(seg_names_all[[i]], G_next = NULL, nyms_network = nyms),
        'local' = calculate_local_cohesion(seg_names_all[[i]], nyms_network = nyms),
        'pairwise' = calculate_pairwise_cohesion(seg_names_all[[i]], nyms_network = nyms)
      )
      names(raw_df) = c('Segment', 'Index', 'Vertex', 'Edge')
      raw_df
    })

    state$indices[[kind]] = res
    state$times[[kind]] = as.numeric(difftime(Sys.time(), start_time, units = 'secs'))
  }

  format_timing_lines = function(include_all_stages = FALSE) {
    lines = character(0)
    if (include_all_stages) {
      if (!is.null(state$times$parsing)) {
        lines = c(lines, paste0('Step 1 (Text processing) = ', format_time_s(state$times$parsing)))
      }
      if (!is.null(state$times$network)) {
        lines = c(lines, paste0('Step 2 (Network construction) = ', format_time_s(state$times$network)))
      }
    }
    for (k in c('global', 'local', 'pairwise')) {
      if (!is.null(state$times[[k]])) {
        label = switch(k,
                       'global' = 'Global cohesion',
                       'local' = 'Local cohesion',
                       'pairwise' = 'Pairwise cohesion')
        lines = c(lines, paste0('Step 3 (', label, ') = ', format_time_s(state$times[[k]])))
      }
    }
    if (length(lines) == 0L) {
      lines = 'No processing times recorded.'
    }
    paste(lines, collapse = '\n')
  }

  render_index_badge = function(kind) {
    if (!is.null(state$indices[[kind]])) {
      span(
        class = 'badge text-bg-success',
        icon('check'),
        format_time_s(state$times[[kind]])
      )
    } else if (!is.null(state$networks)) {
      span(class = 'badge text-bg-secondary', 'Pending')
    } else {
      NULL
    }
  }

  write_processed_to_dir = function(temp_directory) {
    for (y in seq_along(state$parsed_data)) {
      base_name = tools::file_path_sans_ext(state$file_names[y])
      if (!is.null(state$parsed_data[[y]])) {
        openxlsx::write.xlsx(
          state$parsed_data[[y]],
          file.path(temp_directory, paste0(base_name, '_data.xlsx'))
        )
      }
      if (!is.null(state$descriptives[[y]])) {
        openxlsx::write.xlsx(
          state$descriptives[[y]],
          file.path(temp_directory, paste0(base_name, '_descriptives.xlsx'))
        )
      }
    }
  }

  write_networks_to_dir = function(temp_directory) {
    for (y in seq_along(state$network_files)) {
      if (!is.null(state$network_files[[y]])) {
        base_name = tools::file_path_sans_ext(state$file_names[y])
        openxlsx::write.xlsx(
          state$network_files[[y]],
          file.path(temp_directory, paste0(base_name, '_network.xlsx'))
        )
      }
    }
  }

  write_indices_to_dir = function(temp_directory) {
    for (y in seq_along(state$file_names)) {
      combined = get_combined_indices(y)
      if (!is.null(combined)) {
        base_name = tools::file_path_sans_ext(state$file_names[y])
        openxlsx::write.xlsx(
          combined,
          file.path(temp_directory, paste0(base_name, '_cohesion_indices.xlsx'))
        )
      }
    }
  }

  # File upload validation -----------------------------------------------------
  observeEvent(input$file, {
    if (is.null(input$file)) {
      state$files_valid = FALSE
      disable_el(session, 'process_texts')
      nav_show('results', 'error1', select = TRUE)
    } else if (!all(input$file$type == 'text/plain' |
                    tolower(tools::file_ext(input$file$name)) == 'txt')) {
      state$files_valid = FALSE
      disable_el(session, 'process_texts')
      nav_show('results', 'error2', select = TRUE)
    } else {
      state$files_valid = TRUE
      nav_hide('results', 'error1')
      nav_hide('results', 'error2')
      enable_el(session, 'process_texts')
    }
  })

  # Step 1: Process texts ------------------------------------------------------
  observeEvent(input$process_texts, {
    req(state$files_valid, input$file)

    tryCatch({
      start_time = Sys.time()
      model = load_udpipe_model(input$language)

      parsed = lapply(input$file$datapath, function(path) {
        udpipe_parsing(read_text_file(path), input$language, model = model)
      })

      descs = lapply(parsed, function(d) {
        data.frame(
          Variable = c(
            'Number of segments',
            'Number of tokens',
            'Number of unique tokens (words)',
            'Number of unique tokens (lemmas)',
            'Number of unique tokens (stems)'
          ),
          Value = c(
            length(unique(d$segment_id)),
            nrow(d),
            length(unique(d$word)),
            length(unique(d$lemma)),
            length(unique(d$stem))
          ),
          stringsAsFactors = FALSE
        )
      })

      descs_wide = data.frame(
        File = input$file$name,
        `Number of segments` = vapply(descs, function(x) x$Value[1L], numeric(1)),
        `Number of tokens` = vapply(descs, function(x) x$Value[2L], numeric(1)),
        `Number of unique tokens (words)` = vapply(descs, function(x) x$Value[3L], numeric(1)),
        `Number of unique tokens (lemmas)` = vapply(descs, function(x) x$Value[4L], numeric(1)),
        `Number of unique tokens (stems)` = vapply(descs, function(x) x$Value[5L], numeric(1)),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

      state$file_names = input$file$name
      state$file_paths = input$file$datapath
      state$parsed_language = as.character(input$language)
      state$parsed_data = parsed
      state$descriptives = descs
      state$descriptives_wide = descs_wide
      state$times$parsing = as.numeric(difftime(Sys.time(), start_time, units = 'secs'))

      reset_networks_and_indices()

      text_choices = stats::setNames(seq_along(state$file_names), state$file_names)
      updateSelectInput(session, 'selected_text_parsed', choices = text_choices, selected = 1)
      updateSelectInput(session, 'selected_text_network', choices = text_choices, selected = 1)
      updateSelectInput(session, 'selected_text_viz', choices = text_choices, selected = 1)
      updateSelectInput(session, 'selected_text_indices', choices = text_choices, selected = 1)

      enable_el(session, 'build_networks')
      enable_el(session, 'download_processed_texts')
      enable_el(session, 'download_everything')

      nav_show('results', 'tab_parsed', select = TRUE)
      accordion_panel_close('workflow_steps', values = 'step1')
      accordion_panel_open('workflow_steps', values = 'step2')
    }, error = function(e) {
      showNotification(
        paste('Error processing texts:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  # Step 2: Build networks -----------------------------------------------------
  observeEvent(input$build_networks, {
    req(state$parsed_data)

    tryCatch({
      start_time = Sys.time()
      nyms = load_nyms_network(input$vertex_type)

      nets = lapply(state$parsed_data, function(d) {
        create_network(
          d,
          input$lexical,
          input$vertex_type,
          input$edge_type,
          input$weights,
          input$incidence_fidelity,
          compute_segments = FALSE,
          compute_G_next = FALSE,
          nyms = nyms
        )
      })

      seg_names = lapply(nets, function(x) extract_segment_names(x$network))
      seg_counts = vapply(seg_names, length, integer(1))

      net_files = lapply(nets, function(G) {
        v_raw = igraph::as_data_frame(G$network, 'vertices')
        vertices = data.frame(
          Id = as.character(v_raw$id),
          Label = as.character(v_raw$name),
          Timestamp = as.character(v_raw$segments),
          stringsAsFactors = FALSE
        )

        e_raw = igraph::as_data_frame(G$network, 'edges')
        edges = data.frame(
          Source = as.character(e_raw$from),
          Target = as.character(e_raw$to),
          Type = rep.int('Undirected', nrow(e_raw)),
          CohesionEdge = as.numeric(e_raw$cohesion_edge),
          stringsAsFactors = FALSE
        )
        extra_cols = setdiff(names(e_raw), c('from', 'to', 'cohesion_edge'))
        if (length(extra_cols) > 0L) {
          for (col in extra_cols) {
            edges[[col]] = e_raw[[col]]
          }
        }

        list(Vertices = vertices, Edges = edges)
      })

      state$networks = nets
      state$network_files = net_files
      state$nyms = nyms
      state$segment_names = seg_names
      state$segment_counts = seg_counts
      state$network_params = list(
        vertex_type = as.character(input$vertex_type),
        lexical = isTRUE(input$lexical),
        edge_type = as.character(input$edge_type),
        weights = isTRUE(input$weights),
        incidence_fidelity = isTRUE(input$incidence_fidelity)
      )
      state$times$network = as.numeric(difftime(Sys.time(), start_time, units = 'secs'))
      clear_viz_cache()

      reset_indices_only()
      sync_index_buttons()

      enable_el(session, 'download_networks')
      nav_show('results', 'tab_networks', select = TRUE)
      accordion_panel_open('workflow_steps', values = 'step3')
    }, error = function(e) {
      showNotification(
        paste('Error building networks:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  # Step 3: Cohesion indices ---------------------------------------------------
  observeEvent(input$calc_global, {
    req(state$networks)
    tryCatch({
      run_single_index('global')
      sync_index_buttons()
      enable_el(session, 'download_results')
      nav_show('results', 'tab_indices', select = TRUE)
    }, error = function(e) {
      showNotification(
        paste('Error calculating global cohesion:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  observeEvent(input$calc_local, {
    req(state$networks)
    tryCatch({
      run_single_index('local')
      sync_index_buttons()
      enable_el(session, 'download_results')
      nav_show('results', 'tab_indices', select = TRUE)
    }, error = function(e) {
      showNotification(
        paste('Error calculating local cohesion:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  observeEvent(input$calc_pairwise, {
    req(state$networks)
    tryCatch({
      run_single_index('pairwise')
      sync_index_buttons()
      enable_el(session, 'download_results')
      nav_show('results', 'tab_indices', select = TRUE)
    }, error = function(e) {
      showNotification(
        paste('Error calculating pairwise cohesion:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  observeEvent(input$calc_all_indices, {
    req(state$networks)
    tryCatch({
      for (k in c('global', 'local', 'pairwise')) {
        if (is.null(state$indices[[k]])) {
          run_single_index(k)
        }
      }
      sync_index_buttons()
      enable_el(session, 'download_results')
      nav_show('results', 'tab_indices', select = TRUE)
    }, error = function(e) {
      showNotification(
        paste('Error calculating cohesion indices:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  # Sidebar statuses and hints -------------------------------------------------
  output$step1_status = renderUI({
    elems = list()
    if (!is.null(state$parsed_data)) {
      elems[[length(elems) + 1L]] = div(
        class = 'step-status text-success',
        icon('check-circle'),
        sprintf(
          ' Processed %d text(s) in %s.',
          length(state$parsed_data),
          format_time_s(state$times$parsing)
        )
      )

      files_changed = !is.null(input$file) &&
        !identical(input$file$datapath, state$file_paths)
      lang_changed = !identical(as.character(input$language), state$parsed_language)

      if (files_changed || lang_changed) {
        elems[[length(elems) + 1L]] = div(
          class = 'step-stale',
          icon('triangle-exclamation'),
          ' Files or language changed. Click "Process texts" to update.'
        )
      }
    } else if (state$files_valid && !is.null(input$file)) {
      elems[[length(elems) + 1L]] = div(
        class = 'step-status text-muted',
        sprintf('%d file(s) ready to process.', nrow(input$file))
      )
    }
    if (length(elems) == 0L) return(NULL)
    tagList(elems)
  })

  output$step2_hint = renderUI({
    if (is.null(state$parsed_data)) {
      div(
        class = 'text-muted small mb-2',
        icon('lock'),
        ' Complete Step 1 first to enable network construction.'
      )
    } else {
      NULL
    }
  })

  output$step2_status = renderUI({
    req(state$networks)
    elems = list(
      div(
        class = 'step-status text-success',
        icon('check-circle'),
        sprintf(
          ' Built %d network(s) in %s.',
          length(state$networks),
          format_time_s(state$times$network)
        )
      )
    )

    p = state$network_params
    params_changed = !identical(as.character(input$vertex_type), p$vertex_type) ||
      !identical(isTRUE(input$lexical), p$lexical) ||
      !identical(as.character(input$edge_type), p$edge_type) ||
      !identical(isTRUE(input$weights), p$weights) ||
      !identical(isTRUE(input$incidence_fidelity), p$incidence_fidelity)

    if (params_changed) {
      elems[[length(elems) + 1L]] = div(
        class = 'step-stale',
        icon('triangle-exclamation'),
        ' Network settings changed. Click "Build networks" to rebuild.'
      )
    }

    tagList(elems)
  })

  output$step3_hint = renderUI({
    if (is.null(state$networks)) {
      div(
        class = 'text-muted small mb-2',
        icon('lock'),
        ' Complete Step 2 first to enable cohesion index calculation.'
      )
    } else if (!identical(state$parsed_language, '1')) {
      div(
        class = 'step-stale mb-2',
        icon('triangle-exclamation'),
        ' Edge cohesion indices are correct only for English.'
      )
    } else {
      NULL
    }
  })

  output$status_global = renderUI({ render_index_badge('global') })
  output$status_local = renderUI({ render_index_badge('local') })
  output$status_pairwise = renderUI({ render_index_badge('pairwise') })

  # Tab 1: Processed texts outputs ---------------------------------------------
  output$parsed_summary_header = renderUI({
    req(state$parsed_data)
    lang_label = switch(
      state$parsed_language,
      '1' = 'English',
      '2' = 'Portuguese',
      '3' = 'Spanish'
    )
    div(
      class = 'alert alert-success py-2 px-3',
      icon('check-circle'),
      sprintf(
        ' Step 1 complete: %d text(s) processed (%s) in %s.',
        length(state$parsed_data),
        lang_label,
        format_time_s(state$times$parsing)
      )
    )
  })

  output$descriptives_overview = renderTable({
    req(state$descriptives_wide)
    state$descriptives_wide
  })

  output$parsed_tokens_table = DT::renderDT({
    req(state$parsed_data, input$selected_text_parsed)
    idx = as.integer(input$selected_text_parsed)
    req(!is.na(idx), idx >= 1L, idx <= length(state$parsed_data))
    state$parsed_data[[idx]]
  }, options = list(pageLength = 15, scrollX = TRUE))

  # Tab 2: Networks outputs ----------------------------------------------------
  output$networks_summary_header = renderUI({
    req(state$networks, state$network_params)
    p = state$network_params
    v_label = switch(p$vertex_type, '1' = 'token', '2' = 'word', '3' = 'lemma', '4' = 'stem')
    e_label = switch(p$edge_type, '1' = 'line', '2' = 'clique', '3' = 'dependency-based')
    div(
      class = 'alert alert-success py-2 px-3',
      icon('check-circle'),
      sprintf(
        ' Step 2 complete: %d network(s) built in %s (vertex: %s, lexical only: %s, representation: %s, weights: %s, IF: %s).',
        length(state$networks),
        format_time_s(state$times$network),
        v_label,
        ifelse(p$lexical, 'yes', 'no'),
        e_label,
        ifelse(p$weights, 'yes', 'no'),
        ifelse(p$incidence_fidelity, 'yes', 'no')
      )
    )
  })

  output$networks_overview = renderTable({
    req(state$networks, state$network_files, state$file_names, state$segment_counts)
    n = length(state$networks)
    data.frame(
      File = state$file_names,
      Vertices = vapply(state$networks, function(x) as.integer(igraph::vcount(x$network)), integer(1)),
      Edges = vapply(state$networks, function(x) as.integer(igraph::ecount(x$network)), integer(1)),
      `Cohesion edges` = vapply(state$network_files, function(nf) {
        as.integer(sum(as.logical(nf$Edges$CohesionEdge), na.rm = TRUE))
      }, integer(1)),
      Segments = as.integer(state$segment_counts[seq_len(n)]),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })

  output$network_vertices_table = DT::renderDT({
    req(state$network_files, input$selected_text_network)
    idx = as.integer(input$selected_text_network)
    req(!is.na(idx), idx >= 1L, idx <= length(state$network_files))
    state$network_files[[idx]]$Vertices
  }, options = list(pageLength = 15, scrollX = TRUE))

  output$network_edges_table = DT::renderDT({
    req(state$network_files, input$selected_text_network)
    idx = as.integer(input$selected_text_network)
    req(!is.na(idx), idx >= 1L, idx <= length(state$network_files))
    state$network_files[[idx]]$Edges
  }, options = list(pageLength = 15, scrollX = TRUE))

  get_viz_context = function() {
    req(state$networks, input$selected_text_viz)
    idx = as.integer(input$selected_text_viz)
    req(!is.na(idx), idx >= 1L, idx <= length(state$networks))
    G = state$networks[[idx]]$network
    sz = check_network_viz_size(G)
    if (!sz$ok) {
      return(list(idx = idx, G = G, size = sz, coords = NULL, hub_stats = NULL))
    }

    layout_type = if (!is.null(input$viz_layout)) as.character(input$viz_layout) else 'fr'
    layout_key = paste0('layout_', idx, '_', layout_type)
    if (exists(layout_key, envir = viz_cache, inherits = FALSE)) {
      coords = get(layout_key, envir = viz_cache, inherits = FALSE)
    } else {
      coords = compute_network_layout(G, layout_type = layout_type)
      assign(layout_key, coords, envir = viz_cache)
    }

    hub_key = paste0('hubs_', idx)
    if (exists(hub_key, envir = viz_cache, inherits = FALSE)) {
      hub_stats = get(hub_key, envir = viz_cache, inherits = FALSE)
    } else {
      hub_stats = compute_hub_stats(G)
      assign(hub_key, hub_stats, envir = viz_cache)
    }

    list(idx = idx, G = G, size = sz, coords = coords, hub_stats = hub_stats)
  }

  current_viz_key = function() {
    paste(
      as.character(input$selected_text_viz),
      as.character(input$viz_layout),
      as.character(input$viz_labels),
      as.character(input$viz_dimensions),
      as.character(input$viz_spread),
      sep = '|'
    )
  }

  observe({
    if (is.null(state$networks) || is.null(input$selected_text_viz)) {
      disable_el(session, 'download_network_viz')
      disable_el(session, 'viz_adjust_labels')
      return(invisible(NULL))
    }
    idx = as.integer(input$selected_text_viz)
    if (is.na(idx) || idx < 1L || idx > length(state$networks)) {
      disable_el(session, 'download_network_viz')
      disable_el(session, 'viz_adjust_labels')
      return(invisible(NULL))
    }
    sz = check_network_viz_size(state$networks[[idx]]$network)
    if (sz$ok) {
      enable_el(session, 'download_network_viz')
      lmode = if (!is.null(input$viz_labels)) as.character(input$viz_labels) else 'none'
      if (lmode != 'none') {
        enable_el(session, 'viz_adjust_labels')
      } else {
        disable_el(session, 'viz_adjust_labels')
      }
    } else {
      disable_el(session, 'download_network_viz')
      disable_el(session, 'viz_adjust_labels')
    }
  })

  # Invalidate adjusted label coordinates when any view setting changes
  observeEvent(list(
    input$selected_text_viz,
    input$viz_layout,
    input$viz_labels,
    input$viz_dimensions,
    input$viz_spread
  ), {
    adj = viz_adjusted()
    if (!is.null(adj) && !identical(adj$key, current_viz_key())) {
      viz_adjusted(NULL)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$viz_adjust_labels, {
    ctx = get_viz_context()
    req(ctx$size$ok)
    label_mode = if (!is.null(input$viz_labels)) as.character(input$viz_labels) else 'none'
    if (label_mode == 'none') return(invisible(NULL))
    aspect = if (!is.null(input$viz_dimensions)) as.character(input$viz_dimensions) else '16x9'
    spread = if (!is.null(input$viz_spread)) as.numeric(input$viz_spread) else 1.0

    adj = adjust_coords_for_labels(
      ctx$G,
      ctx$coords,
      hub_stats = ctx$hub_stats,
      label_mode = label_mode,
      aspect = aspect,
      spread = spread
    )
    adj$key = current_viz_key()
    viz_adjusted(adj)
  })

  observeEvent(input$viz_clear_adjust, {
    viz_adjusted(NULL)
  })

  output$network_viz_info = renderUI({
    ctx = get_viz_context()
    if (!ctx$size$ok) {
      return(NULL)
    }
    hs = ctx$hub_stats
    hub_preview = if (hs$n_hubs == 0L) {
      'None'
    } else if (hs$n_hubs <= 15L) {
      paste(hs$hub_names, collapse = ', ')
    } else {
      paste0(paste(hs$hub_names[1:15], collapse = ', '), sprintf(' (+%d more)', hs$n_hubs - 15L))
    }

    adj = viz_adjusted()
    adj_note = if (!is.null(adj) && identical(adj$key, current_viz_key())) {
      msg = if (adj$initial_overlaps == 0L) {
        'Labels adjusted (no overlaps detected)'
      } else if (adj$remaining_overlaps == 0L) {
        sprintf('Labels adjusted (%d -> 0 overlaps)', adj$initial_overlaps)
      } else {
        sprintf('Labels adjusted (%d -> %d overlaps)', adj$initial_overlaps, adj$remaining_overlaps)
      }
      div(
        class = 'mt-1 text-success',
        icon('check-circle'),
        ' ',
        msg,
        ' ',
        actionLink('viz_clear_adjust', 'Reset positions')
      )
    } else {
      NULL
    }

    div(
      class = 'small text-muted mb-2',
      HTML(sprintf(
        '<strong>Degree distribution:</strong> mean k&#772; = %.2f, SD &sigma; = %.2f &nbsp;|&nbsp; <strong>Hub threshold</strong> (k<sub>i</sub> &ge; k&#772; + 2&sigma;, Ros&aacute;rio <em>et al.</em>, 2015): <strong>%.2f</strong> &nbsp;|&nbsp; <strong>Hubs (%d):</strong> %s',
        hs$k_mean,
        hs$k_sd,
        hs$threshold,
        hs$n_hubs,
        htmltools::htmlEscape(hub_preview)
      )),
      adj_note
    )
  })

  output$network_viz_container = renderUI({
    ctx = get_viz_context()
    sz = ctx$size
    if (!sz$ok) {
      return(
        div(
          class = 'alert alert-warning mb-0',
          icon('triangle-exclamation'),
          tags$strong(' Network too large for in-app visualization. '),
          sprintf(
            'This network has %d vertices and %d edges (in-app limit: %d vertices and %d edges). ',
            sz$n_vertices, sz$n_edges, sz$max_vertices, sz$max_edges
          ),
          'For large networks, download the network tables via ',
          tags$strong('"2. Networks (.zip)"'),
          ' below and visualize them in ',
          tags$a('Gephi', href = 'https://gephi.org/', target = '_blank', rel = 'noopener noreferrer'),
          ' (ForceAtlas2, community detection, and interactive exploration).'
        )
      )
    }

    dims = if (!is.null(input$viz_dimensions)) as.character(input$viz_dimensions) else '16x9'
    if (identical(dims, '16x16')) {
      div(
        class = 'border rounded bg-white p-2',
        div(
          style = 'max-width: 640px; margin: 0 auto;',
          plotOutput('network_viz_plot', width = '100%', height = '640px')
        )
      )
    } else {
      div(
        class = 'border rounded bg-white p-2',
        plotOutput('network_viz_plot', width = '100%', height = '480px')
      )
    }
  })

  observeEvent(input$viz_contract, {
    cur = if (!is.null(input$viz_spread)) as.numeric(input$viz_spread) else 1.0
    updateSliderInput(session, 'viz_spread', value = max(0.5, round(cur - 0.2, 1)))
  })

  observeEvent(input$viz_expand, {
    cur = if (!is.null(input$viz_spread)) as.numeric(input$viz_spread) else 1.0
    updateSliderInput(session, 'viz_spread', value = min(3.0, round(cur + 0.2, 1)))
  })

  observeEvent(input$viz_spread_reset, {
    updateSliderInput(session, 'viz_spread', value = 1.0)
  })

  output$network_viz_plot = renderPlot({
    ctx = get_viz_context()
    req(ctx$size$ok)
    label_mode = if (!is.null(input$viz_labels)) as.character(input$viz_labels) else 'none'
    aspect = if (!is.null(input$viz_dimensions)) as.character(input$viz_dimensions) else '16x9'
    spread = if (!is.null(input$viz_spread)) as.numeric(input$viz_spread) else 1.0
    edge_type = if (!is.null(state$network_params)) state$network_params$edge_type else NULL
    adj = viz_adjusted()
    use_adj = !is.null(adj) && identical(adj$key, current_viz_key())
    plot_cohesion_network(
      ctx$G,
      if (use_adj) adj$coords else ctx$coords,
      hub_stats = ctx$hub_stats,
      label_mode = label_mode,
      aspect = aspect,
      spread = spread,
      edge_type = edge_type,
      pre_oriented = use_adj
    )
  }, res = 110)

  output$download_network_viz = downloadHandler(
    filename = function() {
      idx = as.integer(input$selected_text_viz)
      base_name = if (!is.na(idx) && idx >= 1L && idx <= length(state$file_names)) {
        tools::file_path_sans_ext(state$file_names[idx])
      } else {
        'network'
      }
      dims = if (!is.null(input$viz_dimensions)) as.character(input$viz_dimensions) else '16x9'
      ext = if (!is.null(input$viz_format) && identical(tolower(input$viz_format), 'svg')) 'svg' else 'png'
      paste0(base_name, '_network_', dims, '_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.', ext)
    },
    content = function(file) {
      ctx = get_viz_context()
      req(ctx$size$ok)
      fmt = if (!is.null(input$viz_format)) as.character(input$viz_format) else 'png'
      dims = if (!is.null(input$viz_dimensions)) as.character(input$viz_dimensions) else '16x9'
      label_mode = if (!is.null(input$viz_labels)) as.character(input$viz_labels) else 'none'
      spread = if (!is.null(input$viz_spread)) as.numeric(input$viz_spread) else 1.0
      edge_type = if (!is.null(state$network_params)) state$network_params$edge_type else NULL
      adj = viz_adjusted()
      use_adj = !is.null(adj) && identical(adj$key, current_viz_key())
      export_network_viz(
        ctx$G,
        if (use_adj) adj$coords else ctx$coords,
        file = file,
        format = fmt,
        dimensions = dims,
        label_mode = label_mode,
        hub_stats = ctx$hub_stats,
        spread = spread,
        edge_type = edge_type,
        pre_oriented = use_adj
      )
    }
  )

  # Tab 3: Cohesion indices outputs --------------------------------------------
  output$indices_summary_header = renderUI({
    req(has_any_index())
    done_parts = character(0)
    for (k in c('global', 'local', 'pairwise')) {
      if (!is.null(state$indices[[k]])) {
        label = switch(k, 'global' = 'Global', 'local' = 'Local', 'pairwise' = 'Pairwise')
        done_parts = c(done_parts, sprintf('%s (%s)', label, format_time_s(state$times[[k]])))
      }
    }
    div(
      class = 'alert alert-success py-2 px-3',
      icon('check-circle'),
      paste(' Calculated indices:', paste(done_parts, collapse = ', '))
    )
  })

  output$indices_means_table = renderTable({
    req(has_any_index(), input$selected_text_indices)
    idx = as.integer(input$selected_text_indices)
    req(!is.na(idx), idx >= 1L, idx <= length(state$file_names))
    df = get_combined_indices(idx)
    req(!is.null(df))
    idx_levels = unique(df$Index)
    data.frame(
      Index = idx_levels,
      Vertex = vapply(idx_levels, function(nm) mean(df$Vertex[df$Index == nm], na.rm = TRUE), numeric(1)),
      Edge = vapply(idx_levels, function(nm) mean(df$Edge[df$Index == nm], na.rm = TRUE), numeric(1)),
      stringsAsFactors = FALSE
    )
  })

  output$indices_detail_table = DT::renderDT({
    req(has_any_index(), input$selected_text_indices)
    idx = as.integer(input$selected_text_indices)
    req(!is.na(idx), idx >= 1L, idx <= length(state$file_names))
    df = get_combined_indices(idx)
    req(!is.null(df))
    df
  }, options = list(pageLength = 15, scrollX = TRUE))

  # Reset ----------------------------------------------------------------------
  observeEvent(input$reset, {
    session$reload()
  })

  # Download handlers ----------------------------------------------------------
  output$download_processed_texts = downloadHandler(
    filename = function() {
      paste0('processed_texts_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.zip')
    },
    content = function(file) {
      req(state$parsed_data, state$descriptives)
      temp_directory = tempfile('cohesionnet_dl_')
      dir.create(temp_directory)
      on.exit(unlink(temp_directory, recursive = TRUE), add = TRUE)

      write_processed_to_dir(temp_directory)

      zip::zip(
        zipfile = file,
        files = dir(temp_directory),
        root = temp_directory
      )
    },
    contentType = 'application/zip'
  )

  output$download_networks = downloadHandler(
    filename = function() {
      paste0('networks_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.zip')
    },
    content = function(file) {
      req(state$network_files)
      temp_directory = tempfile('cohesionnet_dl_')
      dir.create(temp_directory)
      on.exit(unlink(temp_directory, recursive = TRUE), add = TRUE)

      write_networks_to_dir(temp_directory)

      zip::zip(
        zipfile = file,
        files = dir(temp_directory),
        root = temp_directory
      )
    },
    contentType = 'application/zip'
  )

  output$download_results = downloadHandler(
    filename = function() {
      paste0('results_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.zip')
    },
    content = function(file) {
      req(has_any_index())
      temp_directory = tempfile('cohesionnet_dl_')
      dir.create(temp_directory)
      on.exit(unlink(temp_directory, recursive = TRUE), add = TRUE)

      write_indices_to_dir(temp_directory)
      write_text_file(
        format_timing_lines(include_all_stages = FALSE),
        file.path(temp_directory, 'processing_time.txt')
      )

      zip::zip(
        zipfile = file,
        files = dir(temp_directory),
        root = temp_directory
      )
    },
    contentType = 'application/zip'
  )

  output$download_everything = downloadHandler(
    filename = function() {
      paste0('analysis_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.zip')
    },
    content = function(file) {
      req(state$parsed_data)
      temp_directory = tempfile('cohesionnet_dl_')
      dir.create(temp_directory)
      on.exit(unlink(temp_directory, recursive = TRUE), add = TRUE)

      write_processed_to_dir(temp_directory)
      if (!is.null(state$network_files)) {
        write_networks_to_dir(temp_directory)
      }
      if (has_any_index()) {
        write_indices_to_dir(temp_directory)
      }
      write_text_file(
        format_timing_lines(include_all_stages = TRUE),
        file.path(temp_directory, 'processing_time.txt')
      )

      zip::zip(
        zipfile = file,
        files = dir(temp_directory),
        root = temp_directory
      )
    },
    contentType = 'application/zip'
  )

  # Join networks modal --------------------------------------------------------
  bindEvent(observe({
    join_state$files_valid = FALSE
    join_state$file_names = NULL
    join_state$file_paths = NULL
    join_state$joined_graph = NULL
    join_state$joined_tables = NULL
    join_state$input_count = NULL
    join_state$params = NULL
    join_state$elapsed = NULL
    join_state$error_msg = NULL

    showModal(
      modalDialog(
        title = 'Join networks',
        size = 'l',
        easyClose = TRUE,
        p(
          'Select two or more network files in .xlsx format (each containing
          "Vertices" and "Edges" sheets, as exported by CohesionNet) to merge
          them into a single igraph network.'
        ),
        fileInput(
          'networks_to_join',
          'Select multiple network files (.xlsx)',
          multiple = TRUE,
          accept = c(
            '.xlsx',
            'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet'
          )
        ),
        uiOutput('join_files_status'),
        selectInput(
          'join_multiple_edges',
          'Multiple edges handling',
          choices = list(
            'Sum edge weights (count overlaps)' = 'sum',
            'Remove multiple edges (unweighted)' = 'remove',
            'Average edge weights' = 'mean',
            'Keep maximum edge weight' = 'max',
            'Keep all multiple edges (multigraph)' = 'keep'
          ),
          selected = 'sum'
        ),
        checkboxInput('join_remove_loops', 'Remove self-loops', TRUE),
        div(
          class = 'd-flex flex-wrap gap-2 mt-3',
          disabled_el(
            actionButton(
              'join',
              label = 'Join networks',
              icon = icon('object-group'),
              class = 'btn-primary'
            )
          ),
          disabled_el(
            downloadButton(
              'download_joined_network',
              label = 'Download joined network (.xlsx)',
              icon = icon('download'),
              class = 'btn-success'
            )
          )
        ),
        uiOutput('join_result_summary')
      )
    )
  }), input$join_networks)

  observeEvent(input$networks_to_join, {
    join_state$joined_graph = NULL
    join_state$joined_tables = NULL
    join_state$input_count = NULL
    join_state$params = NULL
    join_state$elapsed = NULL
    join_state$error_msg = NULL
    disable_el(session, 'download_joined_network')

    if (is.null(input$networks_to_join)) {
      join_state$files_valid = FALSE
      disable_el(session, 'join')
      return(invisible(NULL))
    }

    all_xlsx = all(tolower(tools::file_ext(input$networks_to_join$name)) == 'xlsx')
    enough_files = nrow(input$networks_to_join) >= 2L

    if (all_xlsx && enough_files) {
      join_state$files_valid = TRUE
      enable_el(session, 'join')
    } else {
      join_state$files_valid = FALSE
      disable_el(session, 'join')
    }
  })

  output$join_files_status = renderUI({
    if (is.null(input$networks_to_join)) {
      return(NULL)
    }

    if (!all(tolower(tools::file_ext(input$networks_to_join$name)) == 'xlsx')) {
      div(
        class = 'step-status text-danger mb-2',
        icon('circle-xmark'),
        ' Invalid file format: all selected files must be .xlsx.'
      )
    } else if (nrow(input$networks_to_join) < 2L) {
      div(
        class = 'step-status text-warning mb-2',
        icon('triangle-exclamation'),
        ' Select at least 2 network files (.xlsx) to join.'
      )
    } else {
      div(
        class = 'step-status text-muted mb-2',
        sprintf('%d network file(s) ready to join.', nrow(input$networks_to_join))
      )
    }
  })

  observeEvent(input$join, {
    req(join_state$files_valid, input$networks_to_join)

    tryCatch({
      start_time = Sys.time()

      graphs = mapply(
        read_network_xlsx,
        input$networks_to_join$datapath,
        input$networks_to_join$name,
        SIMPLIFY = FALSE
      )

      joined_g = join_networks(
        graphs,
        multiple_edges = input$join_multiple_edges,
        remove_loops = isTRUE(input$join_remove_loops)
      )

      joined_tbls = network_to_xlsx_tables(joined_g)

      join_state$joined_graph = joined_g
      join_state$joined_tables = joined_tbls
      join_state$input_count = length(graphs)
      join_state$file_names = input$networks_to_join$name
      join_state$file_paths = input$networks_to_join$datapath
      join_state$params = list(
        multiple_edges = as.character(input$join_multiple_edges),
        remove_loops = isTRUE(input$join_remove_loops)
      )
      join_state$elapsed = as.numeric(difftime(Sys.time(), start_time, units = 'secs'))
      join_state$error_msg = NULL

      enable_el(session, 'download_joined_network')
    }, error = function(e) {
      join_state$joined_graph = NULL
      join_state$joined_tables = NULL
      join_state$input_count = NULL
      join_state$params = NULL
      join_state$elapsed = NULL
      join_state$error_msg = e$message
      disable_el(session, 'download_joined_network')
      showNotification(
        paste('Error joining networks:', e$message),
        type = 'error',
        duration = 10
      )
    })
  })

  output$join_result_summary = renderUI({
    if (!is.null(join_state$error_msg)) {
      return(
        div(
          class = 'alert alert-danger py-2 px-3 mt-3 mb-0',
          icon('circle-xmark'),
          ' ',
          join_state$error_msg
        )
      )
    }

    req(join_state$joined_graph, join_state$joined_tables, join_state$params)

    g = join_state$joined_graph
    tbls = join_state$joined_tables
    p = join_state$params
    mode_label = switch(
      p$multiple_edges,
      'sum' = 'sum weights',
      'remove' = 'remove multiple edges',
      'mean' = 'average weights',
      'max' = 'maximum weight',
      'keep' = 'keep all multiple edges'
    )

    cohesion_info = if ('CohesionEdge' %in% names(tbls$Edges)) {
      sprintf(', %d cohesion edges', sum(as.numeric(tbls$Edges$CohesionEdge) == 1, na.rm = TRUE))
    } else {
      ''
    }

    elems = list(
      div(
        class = 'alert alert-success py-2 px-3 mt-3 mb-0',
        icon('check-circle'),
        sprintf(
          ' Joined %d networks in %s: %d vertices, %d edges%s (mode: %s, self-loops removed: %s).',
          join_state$input_count,
          format_time_s(join_state$elapsed),
          igraph::vcount(g),
          igraph::ecount(g),
          cohesion_info,
          mode_label,
          ifelse(p$remove_loops, 'yes', 'no')
        )
      )
    )

    settings_changed = !identical(as.character(input$join_multiple_edges), p$multiple_edges) ||
      !identical(isTRUE(input$join_remove_loops), p$remove_loops)

    if (settings_changed) {
      elems[[length(elems) + 1L]] = div(
        class = 'step-stale',
        icon('triangle-exclamation'),
        ' Options changed. Click "Join networks" to update the result.'
      )
    }

    tagList(elems)
  })

  output$download_joined_network = downloadHandler(
    filename = function() {
      paste0('joined_network_', format(Sys.time(), '%Y%m%d_%H%M%S'), '.xlsx')
    },
    content = function(file) {
      req(join_state$joined_tables)
      openxlsx::write.xlsx(join_state$joined_tables, file)
    },
    contentType = 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet'
  )
}

# Run the app ------------------------------------------------------------------
shinyApp(ui = ui, server = server)
