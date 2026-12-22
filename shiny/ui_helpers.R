# Lightweight UI helpers replacing shinyjs, shinycssloaders, and readr file I/O

disabled_el = function(tag) {
  shiny::tagAppendAttributes(
    tag,
    disabled = NA,
    class = 'disabled',
    `aria-disabled` = 'true'
  )
}

enable_el = function(session, id) {
  session$sendCustomMessage(
    'cohesionnet_toggle_disabled',
    list(id = id, disabled = FALSE)
  )
}

disable_el = function(session, id) {
  session$sendCustomMessage(
    'cohesionnet_toggle_disabled',
    list(id = id, disabled = TRUE)
  )
}

ui_helpers_head = function() {
  shiny::tags$head(
    shiny::tags$style(shiny::HTML("
      a.shiny-download-link.disabled {
        pointer-events: none;
        opacity: 0.55;
      }
      .cohesionnet-spinner-overlay {
        display: none;
        position: fixed;
        inset: 0;
        background: rgba(255, 255, 255, 0.72);
        z-index: 9999;
        align-items: center;
        justify-content: center;
      }
      .cohesionnet-spinner-overlay.active {
        display: flex;
      }
      .cohesionnet-spinner-ring {
        width: 3rem;
        height: 3rem;
        border: 0.35rem solid #d0d7de;
        border-top-color: #0d6efd;
        border-radius: 50%;
        animation: cohesionnet-spin 0.8s linear infinite;
      }
      @keyframes cohesionnet-spin {
        to { transform: rotate(360deg); }
      }
    ")),
    shiny::tags$script(shiny::HTML("
      Shiny.addCustomMessageHandler('cohesionnet_toggle_disabled', function(msg) {
        var el = document.getElementById(msg.id);
        if (!el) return;
        if (msg.disabled) {
          el.setAttribute('disabled', 'disabled');
          el.classList.add('disabled');
          el.setAttribute('aria-disabled', 'true');
        } else {
          el.removeAttribute('disabled');
          el.classList.remove('disabled');
          el.removeAttribute('aria-disabled');
        }
      });

      (function() {
        var timer = null;
        function showSpinner() {
          var overlay = document.getElementById('cohesionnet-page-spinner');
          if (overlay) overlay.classList.add('active');
        }
        function hideSpinner() {
          if (timer !== null) {
            clearTimeout(timer);
            timer = null;
          }
          var overlay = document.getElementById('cohesionnet-page-spinner');
          if (overlay) overlay.classList.remove('active');
        }
        document.addEventListener('shiny:busy', function() {
          if (timer !== null) clearTimeout(timer);
          timer = setTimeout(showSpinner, 150);
        });
        document.addEventListener('shiny:idle', hideSpinner);
        document.addEventListener('shiny:error', hideSpinner);
        document.addEventListener('shiny:disconnected', hideSpinner);
      })();
    "))
  )
}

page_spinner_ui = function() {
  shiny::div(
    id = 'cohesionnet-page-spinner',
    class = 'cohesionnet-spinner-overlay',
    shiny::div(class = 'cohesionnet-spinner-ring')
  )
}

read_text_file = function(path) {
  txt = paste(readLines(path, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
  sub('^\ufeff', '', txt)
}

write_text_file = function(text, path) {
  writeLines(enc2utf8(as.character(text)), con = path, useBytes = TRUE)
}
