#' helper function for app
#'
#' @param input list of facets run directories
#' @param output progress bar from shiny
#' @return runs serverend
#' @export server
#' @importFrom shinyWidgets radioGroupButtons
#' @importFrom DT datatable
#' @import dplyr
#' @import stringr
#' @import shinyjs
#' @import rhandsontable
#' @import gridExtra
#' @import digest
#' @import httr
#' @import jsonlite

options(shiny.fullstacktrace = TRUE)
options(shiny.sanitize.errors = FALSE)


read_session_data <- function(file_path) {
  if (file.exists(file_path)) {
    return(read.table(file_path, header = TRUE, sep = "\t", stringsAsFactors = FALSE))
  } else {
    return(NULL)
  }
}

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) {
    if (is.null(a)) return(b)
    if (length(a) == 0) return(b)
    if (is.atomic(a) && length(a) == 1 && is.na(a)) return(b)
    if (is.character(a) && length(a) == 1 && !nzchar(a)) return(b)
    a
  }
}


# ---- Simple key=value config reader for VM global.config ----
.read_kv_config <- function(cfg_path) {
  if (!file.exists(cfg_path)) return(list())
  lines <- readLines(cfg_path, warn = FALSE)
  # strip comments and whitespace
  lines <- gsub("#.*$", "", lines)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  out <- list()
  for (ln in lines) {
    m <- regexec("^([A-Za-z0-9_]+)\\s*=\\s*(.*)$", ln)
    mm <- regmatches(ln, m)[[1]]
    if (length(mm) == 3) {
      key <- mm[2]
      val <- mm[3]
      # strip surrounding quotes if present
      val <- trimws(val)
      if (startsWith(val, "\"") && endsWith(val, "\"")) {
        val <- substring(val, 2, nchar(val) - 1)
      }
      out[[key]] <- val
    }
  }
  out
}

# Return restricted paths respecting VM config, else default
get_restricted_paths <- function() {
  if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
    rp <- getOption("fp.restricted_paths", NULL)
    if (is.null(rp)) character(0) else rp
  } else {
    c("/juno/work/ccs/shared/resources/", "/data1/core006/ccs/shared/resources/")
  }
}
# -------------------------------------------------------------

init_fp_paths <- function() {
  mode <- Sys.getenv("FP_MODE", "")
  if (identical(mode, "vm")) {
    base <- Sys.getenv("FP_USER_BASE_WORKDIR", "")
    user <- Sys.getenv("FP_USER_ID", "")
    store_dir <- normalizePath(file.path(base, user), mustWork = FALSE)

    if (!nzchar(base) || !nzchar(user)) {
      warning("[FP] VM mode enabled but FP_USER_BASE_WORKDIR or FP_USER_ID is empty.")
    }

    dir.create(store_dir, recursive = TRUE, showWarnings = FALSE)

    options(
      "fp.store_dir"     = store_dir,
      "fp.session_file"  = file.path(store_dir, ".fp_session.dat"),
      "fp.personal_file" = file.path(store_dir, ".fp_personal.dat")
    )

    # [VM] Load global.config from the *base* workdir (shared across users)
    # File example:
    #   restricted_paths = "/data1/core006/ccs/shared/resources/"
    cfg_path <- file.path(base, "global.config")
    cfg <- .read_kv_config(cfg_path)
    if (!is.null(cfg$restricted_paths)) {
      # allow comma-separated values too
      paths <- unlist(strsplit(cfg$restricted_paths, "\\s*,\\s*"))
      options("fp.restricted_paths" = paths)
    }

    opts_repo <- list(
      impact = cfg$impact_repo_path %||% "",
      tcga   = cfg$tcga_repo_path   %||% "",
      tempo  = cfg$tempo_repo_path  %||% ""
    )
    options("fp.default_repo_paths" = opts_repo)
    # The "Add samples by DMP-ID" repository dropdown; global.config may
    # override any base with repo_base_<key> = /path.
    reg <- vm_repository_registry(if (is.list(cfg)) cfg else list())
    options("fp.vm_repositories" = reg)
    # Repositories where users may not refit, review or edit (see is_read_only_path()).
    options("fp.read_only_bases" = reg$base[reg$read_only])
    # CMO <-> DMP id table for Whole Exome samples. Maintained outside this app
    # and re-read whenever the file changes; global.config may repoint it with
    # wes_sample_tracker = /path.
    options("fp.wes_sample_tracker" =
              (if (is.list(cfg)) cfg$wes_sample_tracker else NULL) %||%
              "/data1/core006/ccs_pipelines/tempo/voyager/sample_tracker.txt")

    message("[FP] VM init: repo defaults = ", paste(
      sprintf("impact=%s, tcga=%s, tempo=%s", opts_repo$impact, opts_repo$tcga, opts_repo$tempo),
      collapse=""
    ))

    # legacy symlinks
    try({
      home_session  <- path.expand("~/.fp_session.dat")
      home_personal <- path.expand("~/.fp_personal.dat")
      if (!file.exists(home_session)  && !file.exists(home_session,  follow.links = TRUE)) {
        file.symlink(getOption("fp.session_file"),  home_session)
      }
      if (!file.exists(home_personal) && !file.exists(home_personal, follow.links = TRUE)) {
        file.symlink(getOption("fp.personal_file"), home_personal)
      }
    }, silent = TRUE)

  } else {
    options(
      "fp.store_dir"     = path.expand("~"),
      "fp.session_file"  = path.expand("~/.fp_session.dat"),
      "fp.personal_file" = path.expand("~/.fp_personal.dat")
    )
  }
}

# Call once at startup
init_fp_paths()

fp_store_dir     <- function() getOption("fp.store_dir")
fp_session_path  <- function() getOption("fp.session_file")
fp_personal_path <- function() getOption("fp.personal_file")

is_vm_mode <- function() identical(Sys.getenv("FP_MODE", ""), "vm")

# --- facetflow login check (VM mode only) -------------------------------------
# facetflow passes FP_AUTH_VERIFY_URL when it wants sessions gated. Browser
# cookies are not port-scoped, so facetflow's Django `sessionid` cookie reaches
# this container too; we hand it back to facetflow, which says whether the
# visitor is logged in and owns FP_SESSION_ID. Local runs never gate.
fp_auth_enabled <- function() is_vm_mode() && nzchar(Sys.getenv("FP_AUTH_VERIFY_URL", ""))

fp_cookie_value <- function(cookie_header, name) {
  if (is.null(cookie_header) || !nzchar(cookie_header)) return("")
  parts <- trimws(strsplit(cookie_header, ";", fixed = TRUE)[[1]])
  hit <- parts[startsWith(parts, paste0(name, "="))]
  if (length(hit) == 0) "" else sub(paste0("^", name, "="), "", hit[1])
}

# Returns list(ok=, status=<http status or NA>, user=<username or "">).
fp_verify_login <- function(cookie_header) {
  sid <- fp_cookie_value(cookie_header, "sessionid")
  if (!nzchar(sid)) return(list(ok = FALSE, status = NA_integer_, user = ""))
  res <- tryCatch(
    httr::GET(Sys.getenv("FP_AUTH_VERIFY_URL"),
              query = list(session = Sys.getenv("FP_SESSION_ID", "")),
              httr::set_cookies(sessionid = sid),
              httr::timeout(5)),
    error = function(e) { message("[FP] auth check failed: ", conditionMessage(e)); NULL })
  if (is.null(res)) return(list(ok = FALSE, status = NA_integer_, user = ""))
  status <- httr::status_code(res)
  user <- ""
  if (status == 200) {
    body <- tryCatch(jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8")),
                     error = function(e) list())
    user <- as.character(body$username %||% "")
  }
  # The container belongs to FP_USER_ID; a different user is never let in.
  ok <- status == 200 && identical(tolower(user), tolower(Sys.getenv("FP_USER_ID", "")))
  list(ok = ok, status = status, user = user)
}

# Deep-link params (?sample=<DMP id>&repo=<key>), re-encoded for facetflow's
# sign-in link so the sample still opens after login.
fp_deeplink_query <- function(url_search) {
  q <- shiny::parseQueryString(url_search %||% "")
  q <- q[intersect(names(q), c("sample", "repo"))]
  if (length(q) == 0) return("")
  paste0("?", paste0(names(q), "=", vapply(q, utils::URLencode, "", reserved = TRUE), collapse = "&"))
}

# Repository key for a deep-linked sample: explicit ?repo= wins, otherwise the
# panel in the tumor id (-IH -> impact_heme, else impact); an id that is not a
# DMP id at all (a CMO id) can only be Whole Exome.
fp_deeplink_repo <- function(sample_id, repo = NULL) {
  if (!is.null(repo) && nzchar(repo)) return(tolower(trimws(repo)))
  if (!grepl("^P-\\d{7}", sample_id)) return("wes")
  if (grepl("^[A-Z]-\\d{7}-T\\d{2}-IH", sample_id)) "impact_heme" else "impact"
}

get_vm_repo_defaults <- function() {
  d <- getOption("fp.default_repo_paths", default = NULL)
  if (is.null(d)) list(impact="", tcga="", tempo="") else d
}

get_vm_repositories <- function() {
  r <- getOption("fp.vm_repositories", default = NULL)
  if (is.null(r)) vm_repository_registry() else r
}

# Identity translator for VM mode; passthrough for now
vm_identity_path <- function(p) {
  if (is_vm_mode()) return(p %||% "")
  p %||% ""
}

fp_personal_dir <- function() {
  # Prefer the UI (user might have overridden), then session_data, then VM default
  p <- input$personal_storage_path %||% session_data$personal_storage_path %||% file.path(fp_store_dir(), "personal")
  if (!nzchar(p)) return("")
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
  if (!grepl("/$", p)) p <- paste0(p, "/")
  p
}




server <-
function(input, output, session) {
  values <- reactiveValues(manifest_metadata = NULL, samples_ready = FALSE, samples_loading = FALSE, dt_sel = NULL, config_file = ifelse( exists("facets_preview_config_file"), facets_preview_config_file, "<not set>"),
                           is_2n = FALSE, is_2n_compare = FALSE,
                           fit_class = NA_character_, fit_class_compare = NA_character_,
                           pair_paths = NULL, pair_paths_compare = NULL,
                           pair_index_2n = NULL, manifest_extra = NULL,
                           loaded_path = NULL, loaded_path_compare = NULL,
                           sample_choices = NULL,
                           geneLevel_note = "", armLevel_note = "")
  output$verbatimTextOutput_sessionInfo <- renderPrint({print(sessionInfo())})
  output$verbatimTextOutput_signAs <- renderText({paste0(system('whoami', intern = T))})

  ignore_storage_change <- reactiveVal(FALSE)
  ignore_storage_change_compare <- reactiveVal(FALSE)
  selected_counts_file <- reactiveVal(NULL)
  skipSampleChange <- reactiveVal(FALSE)

  # --- 2n (facets2n) per-pane state -------------------------------------------
  # A 2n pair is two standard-shaped class subtrees (<pair>/clinical and
  # <pair>/research) presented as ONE sample; each pane tracks which class it is
  # showing so the two can be swapped and compared independently. Every 2n
  # behavior below is gated on these flags, so a standard sample's flow is
  # unchanged.

  vm_prefilled <- reactiveVal(FALSE)

  restricted_paths <- get_restricted_paths()

  session_data <- reactiveValues(
    personal_storage_path = NULL,
    mount_refit_path = NULL,
    session_remote_refit = NULL,
    remote_refit_path = NULL,
    repository_path_impact = NULL,
    remote_path_impact = NULL,
    session_switch_impact = NULL,
    repository_path_tempo = NULL,
    remote_path_tempo = NULL,
    session_switch_tempo = NULL,
    repository_path_tcga = NULL,
    remote_path_tcga = NULL,
    session_switch_tcga = NULL,
    auth_password = NULL,
    password_valid = NULL,
    password_personal = NULL
  )

  # Session markers: with FP_LOG_DIR set these bracket a session in the log file,
  # so a container serving several sessions can still be read per session.
  message(sprintf("[FP] session %s OPENED  user=%s mode=%s version=%s",
                  session$token,
                  Sys.getenv("FP_USER_ID", "unknown"),
                  Sys.getenv("FP_MODE", "local"),
                  as.character(utils::packageVersion("facetsPreview"))))
  session$onSessionEnded(function() {
    message(sprintf("[FP] session %s CLOSED user=%s",
                    session$token, Sys.getenv("FP_USER_ID", "unknown")))
  })

  # facetflow login gate (VM mode only). Fails closed: on anything but a
  # verified owner we show a sign-in modal and register nothing else.
  if (fp_auth_enabled()) {
    auth <- fp_verify_login(session$request$HTTP_COOKIE)
    if (!isTRUE(auth$ok)) {
      message(sprintf("[FP] session %s AUTH DENIED status=%s user=%s",
                      session$token, auth$status, auth$user))
      facetflow_url <- sub("/+$", "", Sys.getenv("FP_FACETFLOW_URL", ""))
      sign_in_url <- paste0(facetflow_url, "/sessions/open/", Sys.getenv("FP_SESSION_ID", ""), "/",
                            fp_deeplink_query(isolate(session$clientData$url_search)))
      showModal(modalDialog(
        title = "Sign in to FacetFlow",
        if (isTRUE(auth$status %in% c(200L, 403L)))
          "This Facets Preview session belongs to another user."
        else
          "Please sign in to FacetFlow to open this Facets Preview session.",
        footer = if (nzchar(facetflow_url))
          tags$a(href = sign_in_url, class = "btn btn-primary", "Sign in to FacetFlow"),
        easyClose = FALSE))
      return(invisible(NULL))
    }
    message(sprintf("[FP] session %s AUTH OK user=%s", session$token, auth$user))
  }

  # Deep link (VM mode only): ?sample=<DMP id>[&repo=<key>] loads the sample and
  # opens the PNG view, as if the user had added it by DMP id and clicked its row.
  # Waits for values$config, i.e. until facets qc / facetsSuite are loaded.
  if (is_vm_mode()) {
    deeplink <- shiny::parseQueryString(isolate(session$clientData$url_search) %||% "")
    deeplink_pending <- reactiveVal(!is.null(deeplink$sample) && nzchar(deeplink$sample))
    observe({
      req(deeplink_pending(), values$config)
      deeplink_pending(FALSE)
      isolate({
        sample_id <- trimws(deeplink$sample)
        repo <- fp_deeplink_repo(sample_id, deeplink$repo)
        reg <- get_vm_repositories()
        entry <- reg[reg$key == repo, , drop = FALSE]
        if (nrow(entry) == 0) {
          showNotification(paste0("Unknown repository '", repo, "'. Use one of: ",
                                  paste(reg$key, collapse = ", ")), type = "error", duration = NULL)
          return()
        }
        r <- resolve_repo_entry_paths(sample_id, entry, load_wes_tracker())
        if (length(r$paths) == 0) {
          showNotification(paste0(r$error, " (", entry$label, ")"), type = "error", duration = NULL)
          updateNavbarPage(session, "navbarPage1", selected = "tabPanel_sampleInput")
          return()
        }
        message(sprintf("[FP] session %s DEEPLINK sample=%s repo=%s", session$token, sample_id, repo))
        paths_text <- paste(r$paths, collapse = "\n")
        updateTextAreaInput(session, "textAreaInput_samplesInput", value = paths_text)
        load_samples_text(paths_text)
        if (isTRUE(values$samples_ready)) open_manifest_row(1)
      })
    })
  }

  # In VM mode warnings go to the session log as they happen rather than being
  # buffered to the end of a top-level call, where they are easy to misattribute.
  if (is_vm_mode()) options(warn = 1)

  shinyjs::hide("div_imageOutput_pngImage2")

  default_geneLevel_columns <- c("sample", "gene", "chrom", "cf.em", "tcn.em", "lcn.em", "cn_state", "filter")
  geneLevel_columns <- reactiveVal(NULL)
  geneLevel_columns_compare <- reactiveVal(NULL)
  shinyjs::hide("displayModeSwitchDiv_geneLevel")


  default_armLevel_columns <- c("sample", "arm", "tcn", "lcn", "cn_length", "arm_length", "frac_of_arm", "cn_state")
  armLevel_columns <- reactiveVal(NULL)
  armLevel_columns_compare <- reactiveVal(NULL)
  shinyjs::hide("displayModeSwitchDiv_armLevel")
  shinyjs::hide("selectColumnsDiv_armLevel")


  valid_hashed_password <- "0c75707e31ad67243d510045c5545401339db24104a5d9947ef57eca0e300307"
  valid_personal_password <- "e2b03f0d6b892667621b9f8cfa54353db7d760f72b8c26f4e9577800f8bc4505"

  session_data_file <- fp_session_path()
  personal_repo_meta_file <- fp_personal_path()
  initial_session_data <- read_session_data(session_data_file)










  if (!is.null(initial_session_data)) {

    updateTextInput(session, "personal_storage_path", value = initial_session_data$personal_storage_path)

    updateTextInput(session, "mount_refit_path", value = initial_session_data$mount_refit_path)
    updateTextInput(session, "remote_refit_path", value = initial_session_data$remote_refit_path)
    shinyWidgets::updateSwitchInput(session, "session_remote_refit", value = initial_session_data$session_remote_refit)

    updateTextInput(session, "repository_path_impact", value = initial_session_data$repository_path_impact)
    updateTextInput(session, "remote_path_impact", value = initial_session_data$remote_path_impact)
    shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = initial_session_data$session_switch_impact)

    updateTextInput(session, "repository_path_tempo", value = initial_session_data$repository_path_tempo)
    updateTextInput(session, "remote_path_tempo", value = initial_session_data$remote_path_tempo)
    shinyWidgets::updateSwitchInput(session, "session_switch_tempo", value = initial_session_data$session_switch_tempo)

    updateTextInput(session, "repository_path_tcga", value = initial_session_data$repository_path_tcga)
    updateTextInput(session, "remote_path_tcga", value = initial_session_data$remote_path_tcga)
    shinyWidgets::updateSwitchInput(session, "session_switch_tcga", value = initial_session_data$session_switch_tcga)

    updateTextInput(session, "auth_password", value = initial_session_data$auth_password)

    # Update the reactiveValues object
    session_data$personal_storage_path <- initial_session_data$personal_storage_path

    session_data$mount_refit_path <- initial_session_data$mount_refit_path
    session_data$remote_refit_path <- initial_session_data$remote_refit_path
    session_data$session_remote_refit <- initial_session_data$session_remote_refit

    session_data$repository_path_impact <- initial_session_data$repository_path_impact
    session_data$remote_path_impact <- initial_session_data$remote_path_impact
    session_data$session_switch_impact <- initial_session_data$session_switch_impact

    session_data$repository_path_tempo <- initial_session_data$repository_path_tempo
    session_data$remote_path_tempo <- initial_session_data$remote_path_tempo
    session_data$session_switch_tempo <- initial_session_data$session_switch_tempo

    session_data$repository_path_tcga <- initial_session_data$repository_path_tcga
    session_data$remote_path_tcga <- initial_session_data$remote_path_tcga
    session_data$session_switch_tcga <- initial_session_data$session_switch_tcga

    session_data$auth_password <- initial_session_data$auth_password
    session_data$password_valid <- 0 #Always assume the password is invalid when reading the file.
    session_data$password_personal <- 0 #Always assume the password is invalid when reading the file.

  }

  # ---- VM: apply defaults if inputs still blank (runs once, no onFlushed/later) ----
  local({
    if (!is_vm_mode()) return()

    defs <- get_vm_repo_defaults()

    set_if_blank <- function(id, value) {
      val <- isolate(input[[id]])
      if (!nzchar(val) && nzchar(value)) {
        updateTextInput(session, id, value = value)
        TRUE
      } else {
        FALSE
      }
    }

    # Repos from global.config (only if still blank after session restore)
    imp_set  <- set_if_blank("repository_path_impact", defs$impact %||% "")
    if (imp_set) updateTextInput(session, "remote_path_impact", value = defs$impact %||% "")
    shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)
    session_data$session_switch_impact <- TRUE

    tcga_set <- set_if_blank("repository_path_tcga",   defs$tcga   %||% "")
    if (tcga_set) updateTextInput(session, "remote_path_tcga",   value = defs$tcga   %||% "")

    tempo_set <- set_if_blank("repository_path_tempo",  defs$tempo  %||% "")
    if (tempo_set) updateTextInput(session, "remote_path_tempo",  value = defs$tempo  %||% "")

    # Personal storage defaults to <store_dir>/personal/ if still blank after session restore
    if (!nzchar(isolate(input$personal_storage_path))) {
      base <- fp_store_dir() %||% ""
      if (nzchar(base)) {
        personal_dir <- file.path(base, "personal")
        dir.create(personal_dir, recursive = TRUE, showWarnings = FALSE)
        if (!grepl("/$", personal_dir)) personal_dir <- paste0(personal_dir, "/")
        updateTextInput(session, "personal_storage_path", value = personal_dir)
        session_data$personal_storage_path <- personal_dir
      }
    }

    if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
      ps <- file.path(fp_store_dir(), "personal")
      dir.create(ps, recursive = TRUE, showWarnings = FALSE)
      if (!grepl("/$", ps)) ps <- paste0(ps, "/")

      # Only prefill if the session file didn't already set it (initial_session_data)
      if (is.null(initial_session_data) || !nzchar(initial_session_data$personal_storage_path)) {
        updateTextInput(session, "personal_storage_path", value = ps)
        session_data$personal_storage_path <- ps
      }
    }


    # Refit remote mirrors local (VM shows as hidden/disabled anyway)
    updateTextInput(session, "remote_refit_path", value = (isolate(input$mount_refit_path) %||% ""))

    # Force all mount switches OFF visually in VM
    shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)
    shinyWidgets::updateSwitchInput(session, "session_switch_tempo",  value = FALSE)
    shinyWidgets::updateSwitchInput(session, "session_switch_tcga",   value = FALSE)
    shinyWidgets::updateSwitchInput(session, "session_remote_refit",  value = FALSE)
  })


  observe({
    values$config_file = ifelse( exists("facets_preview_config_file"), facets_preview_config_file, "<not set>")
    if (!suppressWarnings(file.exists(values$config_file))) {
      showModal(modalDialog( title = "config file not found",
                             'config file not found. Expects \"facets_preview_config_file\" variable in .Rprofile',
                             easyClose = TRUE))
      return(NULL)
    }

    values$config = configr::read.config(values$config_file)

    updateSelectInput(session, "selectInput_repo",
                      choices = as.list(c("none", values$config$repo$name)),
                      selected = "none")

    source(values$config$facets_qc_script)

    library(facetsSuite, lib.loc = values$config$facets_suite_lib)

    shinyjs::html("element_facets_qc_version1", paste0('facets qc version: ', facets_qc_version()))
    shinyjs::html("element_facets_qc_version2", paste0('facets qc version: ', facets_qc_version()))

  })

  observeEvent(input$link_choose_repo, {
    # Change the following line for more examples
    showModal(
      modalDialog(
        selectInput("selectInput_repo", "choose respository:", values$config$repo$name),
        footer = tagList(
          actionButton("actionButton_selectRepo", "Submit"),
          modalButton('Dismiss'))
      )
    )
  })

  observeEvent(input$actionButton_selectRepo, {
    values$selected_repo = as.list(values$config$repo %>% filter(name == input$selectInput_repo) %>% head(n=1))
    shinyjs::html("element_repo_name", paste0('Selected repository: ', values$selected_repo$name))
    shinyjs::html("element_repo_manifest", paste0('manifest file: ', values$selected_repo$manifest_file))
    removeModal()
  })

  #' helper function for app
  #'
  #' @return checks for mount
  #' @export verify_sshfs_mount
  verify_sshfs_mount <- function(watcher_dir) {
    if (values$config$verify_sshfs_mount == "") {
      return(TRUE)
    }
    fs = paste0("/", values$config$verify_sshfs_mount)

    if (!grepl(paste0(":", fs, " "),
               paste(system("mount 2>&1", intern=TRUE), collapse=" ")) |
        grepl("No such file",
              paste(system(paste0("ls ", watcher_dir, " 2>&1"), intern=TRUE), collapse=" "))) {
      shinyjs::showElement(id= "wellPanel_mountFail")
      showModal(modalDialog( title = paste0(fs, " mount not detected"), "Re-mount and try again" ))
      stopApp(1)
      return (FALSE)
    }

    shinyjs::hideElement(id= "wellPanel_mountFail")
    return(TRUE)
  }

  #' helper function for app
  #'
  #' @param selected_sample sampleid
  #' @param selected_sample_path facets run directory containing 'facets_review.manifest'
  #' @return nothing
  #' @export refresh_review_status
  # --- file-access error reporting -------------------------------------------
  # Turn an unreadable/missing/malformed file into an informative modal instead
  # of an uncaught error (which, with shiny.sanitize.errors = FALSE, dumps a
  # stack trace into the UI and leaves the tab blank).
  fp_describe_file_problem <- function(path) {
    if (is.null(path) || length(path) != 1 || is.na(path) || !nzchar(path)) {
      return("no file path was resolved for this run (the run may be incomplete)")
    }
    if (!file.exists(path)) return("the file does not exist")
    if (file.access(path, 4) != 0) {
      owner <- tryCatch({
        info <- file.info(path)
        paste0(" (owner: ", info$uname, ", group: ", info$grname,
               ", mode: ", as.character(info$mode), ")")
      }, error = function(e) "")
      return(paste0("you do not have permission to read it", owner))
    }
    NA_character_
  }

  # Read `path` with `reader`, or explain why it could not be read. Returns NULL
  # on failure, having shown the modal.
  fp_read_or_notify <- function(path, reader, what) {
    problem <- fp_describe_file_problem(path)
    if (!is.na(problem)) {
      showModal(modalDialog(
        title = paste0("Cannot open ", what),
        paste0(path, "\n\n", problem), easyClose = TRUE))
      return(NULL)
    }
    tryCatch(reader(path), error = function(e) {
      showModal(modalDialog(
        title = paste0("Cannot read ", what),
        paste0(path, "\n\ncould not be parsed: ", conditionMessage(e)),
        easyClose = TRUE))
      NULL
    })
  }

  # Run `expr`, reporting a failure as a modal rather than crashing the observer.
  # Returns NULL on failure. Only ERRORS are caught: warnings are routine here
  # (e.g. metadata_init warns when it cannot write facets_qc.txt on a read-only
  # mount) and must not abort the operation.
  fp_try_or_notify <- function(expr, what, extra = NULL) {
    tryCatch(expr, error = function(e) {
      showModal(modalDialog(
        title = paste0("Failed: ", what),
        paste0(conditionMessage(e), if (!is.null(extra)) paste0("\n\n", extra) else ""),
        easyClose = TRUE))
      NULL
    })
  }

  # Is a directory usable for writing (exists + writable)? Returns NA when fine,
  # else a human-readable reason.
  fp_describe_dir_write_problem <- function(dir) {
    if (is.null(dir) || length(dir) != 1 || is.na(dir) || !nzchar(dir)) {
      return("no directory was configured")
    }
    if (!dir.exists(dir)) return("the directory does not exist")
    if (file.access(dir, 2) != 0) return("you do not have permission to write to it")
    NA_character_
  }

  # Sys.getenv(), but treats a set-but-EMPTY variable as unset. facetflow's
  # facets_app.py appends every FP_IRIS_* var to the container environment
  # unconditionally, so a key missing from the VM's .env arrives as "" rather
  # than absent -- and Sys.getenv()'s own `unset` default only fires when the
  # variable is genuinely absent. Without this the documented fallbacks below
  # are dead code the moment the launcher patch is applied.
  fp_getenv <- function(name, default) {
    v <- Sys.getenv(name, "")
    if (!nzchar(trimws(v))) default else trimws(v)
  }

  # The cncf file get_cncf_table() would read for this run/type. Mirrors its
  # prefix + .cncf.edited.txt preference so we can report the real filename.
  cncf_file_for <- function(fit_type, selected_run) {
    if (is.null(selected_run) || nrow(selected_run) == 0) return(NA_character_)
    run_prefix <- if (identical(as.character(fit_type), "Hisens")) {
      selected_run$hisens_run_prefix[1]
    } else {
      selected_run$purity_run_prefix[1]
    }
    if (is.null(run_prefix) || is.na(run_prefix) || !nzchar(run_prefix)) return(NA_character_)
    edited <- paste0(run_prefix, ".cncf.edited.txt")
    if (file.exists(edited)) edited else paste0(run_prefix, ".cncf.txt")
  }

  # get_cncf_table(), but a missing/unreadable/malformed file produces a modal
  # naming the file and the reason instead of an uncaught fread error.
  cncf_table_or_notify <- function(fit_type, selected_run) {
    f <- cncf_file_for(fit_type, selected_run)
    problem <- fp_describe_file_problem(f)
    if (!is.na(problem)) {
      showModal(modalDialog(
        title = "Cannot open the CNCF file",
        paste0(if (is.na(f)) "(no CNCF path could be resolved for this run)" else f,
               "\n\n", problem), easyClose = TRUE))
      return(NULL)
    }
    tryCatch(get_cncf_table(fit_type, selected_run), error = function(e) {
      showModal(modalDialog(
        title = "Cannot read the CNCF file",
        paste0(f, "\n\ncould not be parsed: ", conditionMessage(e)), easyClose = TRUE))
      NULL
    })
  }

  # --- sticky table searches --------------------------------------------------
  # The CNCF / gene-level / arm-level tables are rebuilt from scratch whenever
  # the pane reloads (purity <-> hisens, clinical <-> research, another fit),
  # which used to wipe the search box. DT reports the box's current text as
  # input$<id>_search, but it can't be read back directly: whenever a table
  # renders empty mid-reload (fit 'Not selected', data not ready yet), DT's
  # JS resets that input to NULL. So remember the last real value here --
  # NULLs are ignored, while a user clearing the box arrives as "" and IS
  # kept -- and seed each rebuilt table with it, so the new sample/fit comes
  # up already filtered to whatever was being looked at (e.g. "HLA").
  sticky_dt_tables <- c("datatable_geneLevel", "datatable_armLevel", "datatable_cncf")
  dt_search_memory <- new.env(parent = emptyenv())
  for (tbl in sticky_dt_tables) local({
    table_id <- tbl
    observeEvent(input[[paste0(table_id, "_search")]], {
      assign(table_id, input[[paste0(table_id, "_search")]], envir = dt_search_memory)
    }, ignoreNULL = TRUE)
  })
  # Plain env, not reactive, so typing in the box never re-renders the table.
  keep_dt_search <- function(table_id) {
    list(search = get0(table_id, envir = dt_search_memory, inherits = FALSE,
                       ifnotfound = ""))
  }

  # --- refit job submission ---------------------------------------------------
  # Write a refit command into the queue the refit_manager listener watches.
  # Reports a missing/unwritable queue dir or a failed write as a modal, and
  # returns FALSE, so the caller never claims "Job submitted!" for a job that
  # was never queued (previously a NULL counts file could leave an EMPTY queue
  # file behind and still report success).
  queue_refit_job <- function(queue_file_path, refit_cmd) {
    if (is.null(refit_cmd) || length(refit_cmd) == 0 ||
        !nzchar(trimws(paste(refit_cmd, collapse = "")))) {
      showModal(modalDialog(
        title = "Cannot submit refit",
        "The refit command came out empty, so nothing was queued. Check that a counts file is selected."))
      return(FALSE)
    }

    queue_dir <- dirname(queue_file_path)
    problem <- fp_describe_dir_write_problem(queue_dir)
    if (!is.na(problem)) {
      showModal(modalDialog(
        title = "Cannot submit refit",
        paste0("The refit queue directory could not be used:\n\n", queue_dir,
               "\n\n", problem)))
      return(FALSE)
    }

    ok <- tryCatch({
      writeLines(refit_cmd, con = queue_file_path)
      Sys.chmod(queue_file_path, mode = "0775")
      file.exists(queue_file_path) && file.size(queue_file_path) > 0
    }, error = function(e) {
      showModal(modalDialog(
        title = "Cannot submit refit",
        paste0("Failed to write the refit job:\n\n", queue_file_path,
               "\n\n", conditionMessage(e))))
      FALSE
    })

    if (!isTRUE(ok)) {
      if (file.exists(queue_file_path) && file.size(queue_file_path) == 0) {
        unlink(queue_file_path)
        showModal(modalDialog(
          title = "Cannot submit refit",
          paste0("The refit job file was written empty and has been removed:\n\n",
                 queue_file_path)))
      }
      return(FALSE)
    }
    TRUE
  }

  # --- 2n refit command -------------------------------------------------------
  # Reference-normal set for a 2n pair, keyed on the tumor id's assay + panel
  # version (P-0000000-T01-IM6 -> cv6 solid, ...-IH4 -> cv4 heme). Mirrors the
  # resolution CADENCE's facets_subwf_2n.nf performs; all three files or nothing,
  # because a partial set fails deep inside facets2n.
  resolve_reference_normals_2n <- function(pair_tag, lib_dir) {
    tumor_id <- strsplit(pair_tag, "_", fixed = TRUE)[[1]][1]
    m <- regmatches(tumor_id, regexec("-(IM|IH)([0-9]+)", tumor_id))[[1]]
    if (length(m) != 3) {
      return(list(error = paste0("Could not read an assay/panel version from '", tumor_id,
                                 "', so no facets2n reference normal set could be chosen.")))
    }
    panel   <- if (m[2] == "IH") "heme" else "solid"
    version <- m[3]

    first_existing <- function(candidates) {
      for (c in candidates) {
        f <- file.path(lib_dir, c)
        if (file.exists(f)) return(f)
      }
      NA_character_
    }

    pileup <- first_existing(sprintf("cv%s_%s_reference_normals_r1.snp_pileup.gz", version, panel))
    loess  <- first_existing(sprintf("cv%s_%s_reference_normals_r1.loess.txt", version, panel))
    # Heme targets are always panel-infixed; solid falls back to the bare name.
    # The fallback must NOT be offered to heme, or an IH sample would silently
    # pick up solid targets.
    targets <- if (panel == "heme") {
      first_existing(sprintf("cv%s_heme_picard_targets.interval_list", version))
    } else {
      first_existing(c(sprintf("cv%s_solid_picard_targets.interval_list", version),
                       sprintf("cv%s_picard_targets.interval_list", version)))
    }

    if (is.na(pileup) || is.na(loess) || is.na(targets)) {
      return(list(error = paste0(
        "No complete facets2n reference normal set for ", panel, " cv", version,
        " in:\n\n", lib_dir,
        "\n\nNeeded: cv", version, "_", panel, "_reference_normals_r1.snp_pileup.gz, ",
        "cv", version, "_", panel, "_reference_normals_r1.loess.txt, and the matching ",
        "picard targets interval_list.")))
    }
    list(pileup = pileup, loess = loess, targets = targets, panel = panel, version = version)
  }

  # Build the queued shell script for a 2n refit. Deliberately independent of the
  # standard refit command: a different wrapper (facets-suite-2n), reference
  # normals, a pair-level counts file, and a post-run split into the class
  # subtree. Only the class being viewed is refit: the wrapper always runs the
  # research fits and can only ADD the clinical ones, so a clinical refit runs
  # both and the split step discards the research surplus.
  # Returns list(script=, refit_dirs=, note=) or list(error=).
  build_refit_cmd_2n <- function(sample_id, pair_dir, fit_class, refit_tag,
                                 with_dipLogR, new_dipLogR, min_nhet,
                                 purity_min_nhet, snp_window, normal_depth,
                                 counts_file, purity_cval, hisens_cval) {
    sif <- Sys.getenv("FP_IRIS_2N_SIF", "")
    if (!nzchar(sif)) {
      return(list(error = paste0(
        "2n refits need the facets2n container image. Set FP_IRIS_2N_SIF to the ",
        "facets_2n_cadence .sif on the execution host.")))
    }
    if (!file.exists(sif)) {
      return(list(error = paste0("The configured facets2n container image does not exist:\n\n", sif)))
    }

    lib_dir <- fp_getenv("FP_IRIS_2N_REF_LIB_DIR",
                         "/data1/core005/facetflow/fp/lib/unmatched_pools")
    if (!dir.exists(lib_dir)) {
      return(list(error = paste0(
        "The facets2n reference normal directory does not exist:\n\n", lib_dir,
        "\n\nSet FP_IRIS_2N_REF_LIB_DIR to the directory holding the cv* reference pools.")))
    }

    pair_tag <- basename(pair_dir)
    refs <- resolve_reference_normals_2n(pair_tag, lib_dir)
    if (!is.null(refs$error)) return(list(error = refs$error))

    # The counts file is a property of the PAIR, not of a class subtree.
    # (file.exists is TRUE for a directory, hence the explicit dir.exists.)
    if (is.null(counts_file) || length(counts_file) != 1 || is.na(counts_file) ||
        !nzchar(counts_file) || !file.exists(counts_file) || dir.exists(counts_file)) {
      cand <- file.path(pair_dir, paste0("countsMerged____", pair_tag, ".dat.gz"))
      if (!file.exists(cand)) {
        return(list(error = paste0(
          "No counts file for this pair. Expected:\n\n", cand,
          "\n\nSelect one with 'Select Counts File'.")))
      }
      counts_file <- cand
    }

    # Per-class flags. The wrapper keys dipLogR and cvals by class:
    # -d/--dipLogR and --research-*-cval drive the research fits,
    # --clinical-dipLogR and --clinical-*-cval the clinical ones. The ultra fit
    # keeps the wrapper's default cval.
    is_clinical <- identical(fit_class, "clinical")
    class_flag  <- if (is_clinical) "--clinical " else ""
    diplogr_flag <- ""
    if (isTRUE(with_dipLogR)) {
      diplogr_flag <- if (is_clinical) glue("--clinical-dipLogR {new_dipLogR} ")
                      else             glue("--dipLogR {new_dipLogR} ")
    }
    cval_flags <- if (is_clinical) {
      glue("--clinical-purity-cval {purity_cval} --clinical-hisens-cval {hisens_cval} ")
    } else {
      glue("--research-purity-cval {purity_cval} --research-hisens-cval {hisens_cval} ")
    }
    note <- paste0("The ", fit_class, " fits will be written to ",
                   file.path(pair_dir, fit_class, paste0("refit_", refit_tag)), ".")

    refit_name  <- paste0("refit_", refit_tag)
    staging_dir <- file.path(pair_dir, refit_name)

    binds <- fp_getenv("FP_IRIS_2N_BINDS", "/data1/core005,/data1/core006")
    bind_flags <- paste(sprintf("-B %s", trimws(strsplit(binds, ",")[[1]])), collapse = " ")

    # The R library INSIDE the image, where facets2n is installed. Mirrors the
    # standard refit's FP_IRIS_RLIBS -> --facets-lib-path; the default is where
    # facets_2n_cadence has put it since 0.1.0.
    iris_2n_rlibs <- fp_getenv("FP_IRIS_2N_RLIBS", "/usr/local/lib/R/site-library")

    splitter <- system.file("scripts", "split_facets_2n.py", package = "facetsPreview")
    if (!nzchar(splitter) || !file.exists(splitter)) {
      splitter <- file.path(dirname(getwd()), "scripts", "split_facets_2n.py")
    }
    if (!file.exists(splitter)) {
      return(list(error = paste0(
        "The 2n split script could not be found (inst/scripts/split_facets_2n.py). ",
        "A 2n refit cannot be placed into the clinical/research subtrees without it.")))
    }
    splitter_src <- paste(readLines(splitter, warn = FALSE), collapse = "\n")

    wrapper_cmd <- glue(paste0(
      'singularity exec {bind_flags} {sif} ',
      '/usr/bin/facets-suite/run-facets-wrapper.R ',
      '--everything --legacy-output ', class_flag, '--MandUnormal --refX ',
      '--genome hg19 --seed 100 ',
      '--counts-file {counts_file} ',
      '--sample-id {pair_tag} ',
      '--snp-window-size {snp_window} ',
      '--normal-depth {normal_depth} ',
      '--min-nhet {min_nhet} ',
      '--purity-min-nhet {purity_min_nhet} ',
      cval_flags,
      diplogr_flag,
      '--facets2n-lib-path {iris_2n_rlibs} ',
      '--reference-snp-pileup {refs$pileup} ',
      '--reference-loess-file {refs$loess} ',
      '--targetFile {refs$targets} ',
      '--directory {staging_dir}'))

    # The wrapper emits one flat dir of class-infixed files; the splitter
    # reshapes it into <pair>/<class>/<refit>/ (+ research ultra), exactly as
    # the pipeline's SPLIT_FACETS_2N does, and discards the other class.
    script <- c(
      "#!/bin/bash",
      "set -euo pipefail",
      "",
      paste0("# 2n refit for ", pair_tag, " (", refit_name, ")"),
      paste0("mkdir -p ", shQuote(staging_dir)),
      wrapper_cmd,
      "",
      paste0("# Reshape the flat output into the ", fit_class, " subtree."),
      paste0("SPLIT_SRC=$(mktemp /tmp/split_facets_2n_XXXXXX.py)"),
      "cat > \"$SPLIT_SRC\" <<'FP_SPLIT_EOF'",
      splitter_src,
      "FP_SPLIT_EOF",
      paste0("python3 \"$SPLIT_SRC\" ", shQuote(pair_tag), " ", shQuote(staging_dir),
             " ", shQuote(pair_dir), " ", shQuote(refit_name), " --only ", fit_class),
      "rm -f \"$SPLIT_SRC\"")

    list(script = script,
         refit_dirs = file.path(pair_dir, fit_class, refit_name),
         note = note)
  }

  # Calibrate the dynamic-dipLogR overlay for the plot in the main pane. The
  # plot's y limits derive from the run's segment medians (its cncf) and the
  # orange reference line sits at 0 (2n, axis = cnlr - dipLogR) or at dipLogR
  # (standard, raw cnlr); cnlr_plot_calibration works that out from the PNG.
  # `adjusted` tells the overlay the axis is centred on the fit's dipLogR, so
  # it shows the axis reading (what the plot says) alongside the raw dipLogR
  # (axis + offset, what a refit needs) instead of the raw value alone.
  # Any failure leaves the classic geometry in place rather than breaking the
  # render.
  send_cnlr_calibration <- function(png_filename, fit_type, run) {
    calib <- tryCatch({
      prefix <- if (identical(fit_type, "Hisens")) run$hisens_run_prefix[1] else run$purity_run_prefix[1]
      dip    <- if (identical(fit_type, "Hisens")) run$hisens_run_dipLogR[1] else run$purity_run_dipLogR[1]
      cncf   <- paste0(prefix, ".cncf.txt")
      cm <- if (!is.na(prefix) && file.exists(cncf)) {
        d <- data.table::fread(cncf, select = "cnlr.median", showProgress = FALSE)
        d$cnlr.median
      } else NULL
      cnlr_plot_calibration(png_filename, cm, suppressWarnings(as.numeric(dip)))
    }, error = function(e) cnlr_calibration_legacy())
    session$sendCustomMessage("cnlrCalibration", calib[c("top", "height", "v_top", "v_bottom", "offset", "adjusted")])
    invisible(calib)
  }

  # --- 2n helpers -------------------------------------------------------------
  # shinyWidgets::updateRadioGroupButtons() re-renders the group whenever
  # `choices` is passed, using ITS OWN defaults (status "default", not
  # justified) instead of what ui.R declared -- so every choices update must
  # restate the UI styling or the buttons turn grey and lose their width.
  update_fit_type_buttons <- function(inputId, choices = NULL, selected = NULL) {
    shinyWidgets::updateRadioGroupButtons(session, inputId, choices = choices, selected = selected,
                                          status = "primary", size = "normal", justified = TRUE)
  }
  update_fit_class_buttons <- function(inputId, choices = NULL, selected = NULL) {
    shinyWidgets::updateRadioGroupButtons(session, inputId, choices = choices, selected = selected,
                                          status = "info", size = "sm", justified = TRUE)
  }

  # The run-type group is ONE DOM element reused across samples, so a choice
  # set injected for a 2n sample (Ultra) survives into the next standard sample
  # unless it is explicitly re-rendered. Track what is rendered per pane and
  # re-render only on change: a standard-only session never leaves the UI's
  # initial Purity/Hisens and keeps the original selected-only update.
  rendered_fit_types <- list(main = c('Purity', 'Hisens'), compare = c('Purity', 'Hisens'))
  push_fit_type_choices <- function(pane, choices, selected) {
    inp <- if (identical(pane, "compare")) "radioGroupButton_fitType_compare" else "radioGroupButton_fitType"
    if (identical(rendered_fit_types[[pane]], choices)) {
      shinyWidgets::updateRadioGroupButtons(session, inp, selected = selected)
    } else {
      rendered_fit_types[[pane]] <<- choices
      update_fit_type_buttons(inp, choices = choices, selected = selected)
    }
  }
  # Full authorization: the in-app full-access password. This is the ONLY gate on
  # the Ultra run type (FP_ACCESS_LEVEL is not consulted).
  authorized_full <- function() isTRUE(session_data$password_valid == 1)

  # Single entry point for loading a sample's runs into a pane. Standard samples
  # take exactly the path they always did (metadata_init with the same
  # update_qc_file the caller passed); 2n samples route to metadata_init_2n and
  # populate the pane's class state.
  load_runs_for_pane <- function(pane, sample_id, sample_path, progress = NULL,
                                 update_qc_file = TRUE) {
    id <- sample_identity_2n(sample_path)

    # metadata_init reads every fit's .out and .Rdata; an unreadable or corrupt
    # one used to abort the whole observer with a raw stack trace. Report it and
    # let the caller's "no runs" handling take over.
    runs <- fp_try_or_notify(
      if (isTRUE(id$is_2n)) {
        metadata_init_2n(sample_id, sample_path, progress, update_qc_file)
      } else {
        metadata_init(sample_id, sample_path, progress, update_qc_file)
      },
      what = "loading FACETS runs",
      extra = paste0("Sample: ", sample_id, "\nPath: ", sample_path,
                     "\n\nCheck that the run directory is readable and its ",
                     "output files are complete."))

    pair_paths <- if (isTRUE(id$is_2n) && !is.na(id$class)) {
      list(clinical = id$path_clinical, research = id$path_research)
    } else NULL

    if (identical(pane, "compare")) {
      values$is_2n_compare         <- isTRUE(id$is_2n)
      values$fit_class_compare     <- id$class
      values$pair_paths_compare    <- pair_paths
      values$loaded_path_compare   <- sample_path
    } else {
      values$is_2n                 <- isTRUE(id$is_2n)
      values$fit_class             <- id$class
      values$pair_paths            <- pair_paths
      values$loaded_path           <- sample_path
    }

    runs
  }

  # The samples table may hold the same tag from two repositories; resolve the
  # dropdown's tag to ONE row, preferring the tree already loaded in the pane.
  # `value` is what the sample dropdown holds: a bare tag, or a disambiguated
  # "TAG (repo)" entry from sample_choices_2n. Resolve it through the choice
  # table first; a bare tag (or a stale value) falls back to the tag lookup.
  manifest_row_for <- function(value, prefer_path = NULL) {
    mm <- values$manifest_metadata
    ch <- values$sample_choices
    if (!is.null(ch) && !is.null(mm) && nrow(ch) > 0 && length(value) == 1 && !is.na(value)) {
      i <- match(value, ch$key)
      if (!is.na(i)) {
        j <- match(ch$path[i], mm$path)
        if (!is.na(j)) return(mm[j, , drop = FALSE])
      }
    }
    pick_manifest_row_2n(mm, value, prefer_path)
  }
  # The dropdown value that names a given manifest row (by path).
  sample_choice_for_path <- function(path, fallback = "") {
    ch <- values$sample_choices
    if (is.null(ch) || nrow(ch) == 0 || is.null(path) || length(path) != 1) return(fallback)
    i <- match(path, ch$path)
    if (is.na(i)) fallback else ch$key[i]
  }
  sample_choice_keys <- function(fallback_ids) {
    ch <- values$sample_choices
    if (is.null(ch) || nrow(ch) == 0) fallback_ids else ch$key
  }
  manifest_default_fit <- function(sample_id, prefer_path = NULL) {
    row <- manifest_row_for(sample_id, prefer_path)
    if (is.null(row)) NA_character_ else as.character(row$default_fit_name[1])
  }

  # Fit choices for a pane's dropdowns. Rule 15: ultra fits are view-only and are
  # never selectable, so they never appear in a fit or best-fit dropdown. On a
  # standard sample there are no ultra rows, so this is the identity.
  fit_choices_for_pane <- function(runs, is_2n = TRUE) {
    if (is.null(runs) || nrow(runs) == 0) return(character(0))
    strip_ultra_fits_2n(unlist(runs$fit_name))
  }

  # Keep the Purity/Hisens(/Ultra) selector's choices in step with the pane's 2n
  # status, authorization and selected fit. Returns without touching the widget
  # for a standard sample, so its choices stay exactly as the UI declared them.
  sync_fit_type_choices <- function(pane = "main") {
    is_cmp <- identical(pane, "compare")
    is_2n  <- if (is_cmp) values$is_2n_compare else values$is_2n

    runs <- if (is_cmp) values$sample_runs_compare else values$sample_runs
    fit  <- if (is_cmp) input$selectInput_selectFit_compare else input$selectInput_selectFit

    # A standard pane (or no fit yet) always gets the base pair; this is what
    # clears a stale Ultra left behind by a previous 2n sample.
    ch <- if (is.null(fit) || fit == "Not selected") c('Purity', 'Hisens')
          else fit_type_choices_2n(is_2n, authorized_full(), runs, fit)
    cur <- if (is_cmp) input$radioGroupButton_fitType_compare else input$radioGroupButton_fitType
    sel <- if (!is.null(cur) && cur %in% ch) cur else "Purity"

    push_fit_type_choices(pane, ch, sel)
    invisible(NULL)
  }

  # Show/hide the Clinical/Research toggle for a pane and point it at the pane's
  # current class. Standard panes only get the hide.
  finalize_pane_2n <- function(pane = "main") {
    is_cmp <- identical(pane, "compare")
    is_2n  <- if (is_cmp) values$is_2n_compare else values$is_2n
    div_id <- if (is_cmp) "div_fitClass_compare" else "div_fitClass"
    inp_id <- if (is_cmp) "radioGroupButton_fitClass_compare" else "radioGroupButton_fitClass"

    pp  <- if (is_cmp) values$pair_paths_compare else values$pair_paths
    cls <- if (is_cmp) values$fit_class_compare else values$fit_class

    if (!isTRUE(is_2n) || is.null(pp) || is.na(cls)) {
      shinyjs::hide(div_id)
      return(invisible(NULL))
    }

    # Only offer classes that actually exist on disk.
    present <- fit_classes_2n()[!is.na(unlist(pp[fit_classes_2n()]))]
    choices <- setNames(present, tools::toTitleCase(present))

    # Pushing the loaded class is a no-op for swap_fit_class by construction
    # (it ignores a toggle event that names the class already loaded).
    update_fit_class_buttons(inp_id,
                             choices = as.character(names(choices)),
                             selected = tools::toTitleCase(cls))
    shinyjs::show(div_id)
    invisible(NULL)
  }

  refresh_review_status <- function(selected_sample, selected_sample_path, facets_runs) {
    review_df <- get_review_status(selected_sample, selected_sample_path)
    if ( dim(review_df)[1] > 0) {
      gicon <- function(x) as.character(icon(x, lib = "glyphicon"))

      output$datatable_fitReviews <- DT::renderDataTable({
        DT::datatable(facets_runs %>%
                        mutate(facets_qc = ifelse(facets_qc, gicon('ok'), gicon('remove'))) %>%
                        mutate(is_best_fit = ifelse(is_best_fit, gicon('thumbs-up'), '')) %>%
                        select(fit_name, facets_qc, facets_qc_version, manual_review_best_fit = is_best_fit) %>%
                        unique,
                      selection=list(mode='single'),
                      colnames = c('Fit', 'facets QC', 'facets QC ver.','Reviewed as best fit?'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets = 0:2)),
                                     pageLength = 100, dom='t'),
                      rownames=FALSE, escape = F)
      })

      output$datatable_reviewHistory <- DT::renderDataTable({
        DT::datatable(review_df %>%
                        filter(review_status != 'not_reviewed') %>%
                        mutate(use_only_purity_run = ifelse(use_only_purity_run, gicon('ok-sign'), '')) %>%
                        mutate(use_edited_cncf = ifelse(use_edited_cncf, gicon('ok-sign'), '')) %>%
                        mutate(facets_qc = ifelse(facets_qc, gicon('ok'), gicon('remove'))) %>%
                        dplyr::select(-sample, -path, -facets_suite_version) %>%
                        dplyr::arrange(desc(date_reviewed)) %>%
                        select(fit_name, review_status, facets_qc, facets_qc_version, review_notes,
                               reviewed_by, date_reviewed, use_only_purity_run, use_edited_cncf,
                               reviewer_set_purity),
                      selection=list(mode='single'),
                      colnames = c('Fit', 'Review Status', 'facets QC', 'facets QC ver.', 'Notes',
                                   'Reviewer', 'Date Reviewed', 'Use purity run only?',
                                   'Use edited.cncf.txt?', 'Reviewer set purity:'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets = 0:6)),
                                     pageLength = 100, dom = 't'),
                      rownames=FALSE, escape = F)
      })
    }
  }

  shinyjs::hideElement("button_saveChanges")



  observeEvent(input$reviewTabsetPanel, {
    if (input$reviewTabsetPanel == "cBioPortal") {

      #selected_sample <- paste(unlist(values$manifest_metadata[input$datatable_samples_rows_selected, 1]), collapse = "")
      row <- manifest_row_for(input$selectInput_selectSample, values$loaded_path)
      selected_sample <- if (is.null(row)) "" else as.character(row$sample_id[1])

      dmp_id <- if (is.null(row) || !("dmp_id" %in% names(row))) NA else row$dmp_id[1]

      url <- NULL
      if (!is.null(dmp_id) && !is.na(dmp_id)) {
        url <- paste0('https://cbioportal.mskcc.org/patient?studyId=mskimpact&caseId=', dmp_id)
      } else if (grepl('P\\-\\d{7}.*', selected_sample)) {
        patient_id <- gsub("\\-T.*", "", selected_sample)
        url <- paste0('https://cbioportal.mskcc.org/patient?studyId=mskimpact&caseId=', patient_id)
      } else {
        showModal(modalDialog(title = "Not a valid DMP ID", "Cannot open this sample in cBioPortal"))
        return()
      }

      # Send the URL to the client-side to open in the user's browser
      session$sendCustomMessage(type = 'openURL', message = url)
      updateTabsetPanel(session, "reviewTabsetPanel", selected = "png_image_tabset")
    }
  })

  # --- Session env banner renderer ---
  observe({
    # no-op; keeps a spot if you later want reactivity
  })

  observe({
    if (is_vm_mode()) {
      shinyjs::hide("session_personal_storage_section")
    }
  })

  # Hide repo/edit sections in VM; keep visible in local
  observeEvent(TRUE, {
    if (!is_vm_mode()) return()

    # VM only: the repository dropdown that scopes the DMP-ID loader.
    reg <- get_vm_repositories()
    updateSelectInput(session, "selectInput_vmRepository",
                      choices = reg$label, selected = reg$label[1])
    shinyjs::show("div_vmRepository")

    # Hide the whole UI blocks (make sure you added these ids in ui.R)
    for (sec in c("section_impact", "section_tempo", "section_tcga", "section_refit")) {
      shinyjs::hide(sec)
    }

    # Disable all inputs inside those sections (belt & suspenders)
    to_disable <- c(
      # IMPACT
      "repository_path_impact", "remote_path_impact", "session_switch_impact",
      # TEMPO
      "repository_path_tempo",  "remote_path_tempo",  "session_switch_tempo",
      # TCGA
      "repository_path_tcga",   "remote_path_tcga",   "session_switch_tcga",
      # Refit
      "mount_refit_path", "remote_refit_path", "session_remote_refit"
    )
    lapply(to_disable, function(id) shinyjs::disable(id))

    # Ensure all mount switches are OFF visually too
    shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = FALSE)
    shinyWidgets::updateSwitchInput(session, "session_switch_tempo",  value = FALSE)
    shinyWidgets::updateSwitchInput(session, "session_switch_tcga",   value = FALSE)
    shinyWidgets::updateSwitchInput(session, "session_remote_refit",  value = FALSE)
  }, once = TRUE, ignoreInit = FALSE)


  output$fp_session_banner <- renderUI({
    null_if_empty <- function(x) if (nzchar(x)) x else "null"
    show_or_unset <- function(x) if (nzchar(x)) x else "(unset)"

    # env vars
    fp_mode              <- Sys.getenv("FP_MODE", "")
    fp_user_id           <- Sys.getenv("FP_USER_ID", "")
    fp_user_base_workdir <- Sys.getenv("FP_USER_BASE_WORKDIR", "")
    fp_user_workdir      <- Sys.getenv("FP_USER_WORKDIR", "")

    base_rows <- list(
      list(label = "facets-preview",       value = as.character(utils::packageVersion("facetsPreview"))),
      list(label = "FP_MODE",              value = null_if_empty(fp_mode)),
      list(label = "FP_USER_ID",           value = null_if_empty(fp_user_id)),
      list(label = "FP_SESSION_ID",        value = show_or_unset(Sys.getenv("FP_SESSION_ID", ""))),
      list(label = "FP_LOG_DIR",           value = show_or_unset(Sys.getenv("FP_LOG_DIR", ""))),
      list(label = "FP_USER_BASE_WORKDIR", value = null_if_empty(fp_user_base_workdir)),
      list(label = "FP_USER_WORKDIR",      value = null_if_empty(fp_user_workdir)),
      list(label = "fp_session_path()",    value = tryCatch(fp_session_path(),  error = function(e) "null")),
      list(label = "fp_personal_path()",   value = tryCatch(fp_personal_path(), error = function(e) "null"))
    )

    vm_rows <- list()
    if (is_vm_mode()) {
      defs <- get_vm_repo_defaults()
      # fall back to VM defaults if inputs are still blank at first render
      imp <- isolate(input$repository_path_impact); if (!nzchar(imp)) imp <- defs$impact %||% ""
      tcg <- isolate(input$repository_path_tcga);   if (!nzchar(tcg)) tcg <- defs$tcga   %||% ""
      tmp <- isolate(input$repository_path_tempo);  if (!nzchar(tmp)) tmp <- defs$tempo  %||% ""
      rft <- isolate(input$mount_refit_path) %||% ""

      vm_rows <- list(
        list(label = "IMPACT Path", value = show_or_unset(imp)),
        list(label = "TCGA Path",   value = show_or_unset(tcg)),
        list(label = "TEMPO Path",  value = show_or_unset(tmp)),
        list(label = "Refit Path",  value = show_or_unset(rft))
      )
    }

    rows <- c(base_rows, vm_rows)

    div(
      style = "margin-bottom:12px;padding:12px;border:1px solid #ddd;border-radius:8px;background:#f8f9fa;",
      tags$div(style="display:flex;align-items:center;gap:8px;margin-bottom:6px;",
               tags$strong(style="font-size:16px;", "Session")),
      tags$table(
        style="width:100%;border-collapse:collapse;font-family:monospace;font-size:12px;",
        tags$tbody(
          lapply(rows, function(r) {
            tags$tr(
              tags$td(style="width:220px;padding:2px 6px;color:#333;font-weight:600;", r$label),
              tags$td(style="padding:2px 6px;word-break:break-all;", r$value)
            )
          })
        )
      )
    )
  })





  observeEvent(input$button_repoSamplesInput, {

    if (!is_vm_mode() && is.null(values$selected_repo))  {
      showModal(modalDialog(title = "Failed",
                            paste0("No facets repository selected. Please choose one.")
      ))
      return(NULL)
    }

    # make sure the sample input string is the right format
    tumor_ids <- gsub(' |\\s|\\t', '', input$textAreaInput_repoSamplesInput)

    if (!grepl(values$selected_repo$tumor_id_format, tumor_ids)) {
      showModal(modalDialog(title = "Incorrect format!",
                            paste0("Tumor Sample IDs are in incorrect format. ",
                                   "Expecting one or more (comma-separated) IDs")
                            ))
      return(NULL)
    }
    values$loaded_time = Sys.time()

    tumor_ids <- unlist(strsplit(tumor_ids, ","))

    updateNavbarPage(session, "navbarPage1", selected = "tabPanel_samplesManifest")

    progress <- shiny::Progress$new()
    on.exit(progress$close())
    progress$set(message = "Reading Samples:", value = 0)

    # local
    manifest_file <- values$selected_repo$manifest_file

    # VM override
    if (is_vm_mode()) {
      # Pull the root from the inputs/session_data/defaults, in that order
      impact_root <- input$remote_path_impact %||% session_data$remote_path_impact %||% get_vm_repo_defaults()$impact

      # Keep the same manifest file name the config uses, just relocate it under the VM root.
      mf <- basename(manifest_file %||% "facets_repo_manifest.txt")
      manifest_file <- file.path(impact_root, mf)
    }

    # A 2n cohort manifest carries one row per (pair, class) sharing a tag, which
    # would give two manifest rows with the same sample_id -- and every
    # path[sample_id %in% input] lookup would paste the two class paths together.
    # Collapse each pair to its default class (research); the sibling path is kept
    # in the side index the class toggle reads. No-op on a standard manifest.
    # load_repo_samples() stop()s on a missing/unreadable/malformed manifest.
    repo_meta <- fp_try_or_notify(
      collapse_manifest_2n(load_repo_samples(tumor_ids, manifest_file, progress)),
      what = "loading the repository manifest",
      extra = paste0("Manifest: ", manifest_file))
    if (is.null(repo_meta)) {
      values$samples_loading <- FALSE
      values$samples_ready <- FALSE
      return(NULL)
    }
    values$manifest_metadata <- repo_meta$metadata
    values$pair_index_2n     <- repo_meta$pair_index

    num_samples_queried = length(tumor_ids)
    num_samples_found = nrow(values$manifest_metadata)
    if (num_samples_queried != num_samples_found) {
      showModal(modalDialog(title = "Warning!",
                            paste0("Note: Only ", num_samples_found, " of the ", num_samples_queried,
                                   " Tumor IDs queried are found in the respository.")
      ))
      if (num_samples_found == 0) {
        return(NULL)
      }
    }
    values$submitted_refits <- c()
  })

  # Load the manifest from newline/space/comma-separated sample paths. Called by
  # the Load Samples button and by the VM deep-link autoload.
  load_samples_text <- function(input_text) {

    values$samples_ready <- FALSE
    values$samples_loading <- TRUE



    #print("button_samplesInput-1")


    #print(input_text)

    # If the input is empty, return early and do nothing
    if (is.null(input_text) || nzchar(trimws(input_text)) == FALSE) {
      values$samples_loading <- FALSE
      values$samples_ready <- FALSE
      return()  # Exit the function without doing anything
    }

    #print(lines)
    # Split the input by newline, space, tab, or comma
    lines <- unlist(strsplit(input_text, "[,\t \n]+"))

    # Remove any empty strings from the list of lines
    lines <- lines[nzchar(lines)]

    # If no valid lines remain after cleaning, return early
    if (length(lines) == 0) {
      values$samples_loading <- FALSE
      values$samples_ready <- FALSE
      return()
    }

    #print("button_samplesInput-2")


    # Initialize a list to store non-existing paths
    non_existing_paths <- list()

    # Check if each path exists, keep only the ones that exist
    existing_lines <- lines[sapply(lines, function(path) {
      if (dir.exists(path)) {
        return(TRUE)  # Keep the path if the folder exists
      } else {
        non_existing_paths <<- append(non_existing_paths, path)  # Add non-existing path to list
        return(FALSE)  # Exclude the path
      }
    })]

    #print("button_samplesInput-3")


    # If any non-existing paths were found, display a warning notification
    if (length(non_existing_paths) > 0) {
      showNotification(paste("The following paths do not exist and were not loaded:",
                             paste(non_existing_paths, collapse = ", ")),
                       type = "warning", duration = 8)
    }

    # If no valid paths remain after cleaning, return early
    if (length(existing_lines) == 0) {
      values$samples_loading <- FALSE
      values$samples_ready <- FALSE
      return()
    }

    #print("button_samplesInput-4")


    # Join cleaned lines with newline as separator
    cleaned_text <- paste(existing_lines, collapse = "\n")

    #print(list(list(className = 'dt-center', targets = 0:9)))

    # Reset selected repo and loaded time
    values$selected_repo <- NULL
    values$loaded_time <- Sys.time()

    #print("button_samplesInput-5")


    # Update the navbar to the "tabPanel_samplesManifest" tab
    updateNavbarPage(session, "navbarPage1", selected = "tabPanel_samplesManifest")

    # Create and manage the progress bar
    progress <- shiny::Progress$new()
    on.exit(progress$close())
    progress$set(message = "Reading Samples:", value = 0)

    # Process the cleaned manifest (split again by newline just to ensure consistency)
    manifest <- unlist(stringr::str_split(cleaned_text, "\n"))

    # A 2n PAIR dir (from the repository loader or pasted by hand) loads as its
    # default class subtree; class dirs and standard dirs pass through.
    manifest <- vapply(manifest, resolve_2n_pair_dir, character(1), USE.NAMES = FALSE)

    #print("button_samplesInput-6")


    # Call the function to load the samples.
    # 2n class subtrees are loaded by load_samples_2n, which keys them by the PAIR
    # tag and collapses each pair to one row -- load_samples() would name them
    # after their own dir ("clinical"/"research") and self-heal a missing manifest
    # through the standard ruleset. Standard paths keep the original loader
    # untouched. (load_samples() loops 1:length(manifest) and errors on an empty
    # vector, hence the guards.)
    is_2n_path <- vapply(manifest, function(p) isTRUE(is_facets2n_sample(p)), logical(1))
    manifest_metadata <- data.frame()
    if (any(!is_2n_path)) {
      manifest_metadata <- load_samples(manifest[!is_2n_path], progress)
    }
    if (any(is_2n_path)) {
      meta_2n <- load_samples_2n(manifest[is_2n_path], progress)
      manifest_metadata <- if (nrow(manifest_metadata) == 0) meta_2n
                           else rbind(manifest_metadata, meta_2n)
    }
    values$pair_index_2n <- pair_index_2n(manifest[is_2n_path])
    #print("button_samplesInput-6.5")
    values$manifest_metadata <- manifest_metadata
    # Dropdown entries: bare tags, disambiguated only where a tag repeats.
    values$sample_choices <- sample_choices_2n(manifest_metadata,
                                               if (is_vm_mode()) get_vm_repositories() else NULL)

    # VM: per-class best fits, reviewers and repository labels for the samples
    # table. A SIDE table -- manifest_metadata's columns stay positional.
    values$manifest_extra <- NULL
    if (is_vm_mode() && nrow(manifest_metadata) > 0) {
      progress$set(message = "Summarising reviews:", value = 0)
      values$manifest_extra <- manifest_extra_vm(manifest_metadata, get_vm_repositories(), progress)
    }

    #print("button_samplesInput-7")


    # Reset submitted refits
    values$submitted_refits <- c()

    values$samples_loading <- FALSE
    values$samples_ready <- is.data.frame(values$manifest_metadata) && nrow(values$manifest_metadata) > 0
  }

  observeEvent(input$button_samplesInput, {
    load_samples_text(input$textAreaInput_samplesInput)
  })




  output$datatable_samples <- DT::renderDataTable({
    # If still loading, show a lightweight placeholder (prevents Ajax error)
    if (isTRUE(values$samples_loading)) {
      return(
        DT::datatable(
          data.frame(Status = "Loading samples manifest…"),
          options = list(dom = 't', paging = FALSE),
          rownames = FALSE
        )
      )
    }

    # Wait until the manifest is marked “ready”
    req(isTRUE(values$samples_ready))

    tryCatch({
      mm <- values$manifest_metadata

      # Safety: if something toggled the flag but data is empty, show guidance
      if (is.null(mm) || !is.data.frame(mm) || nrow(mm) == 0) {
        return(
          DT::datatable(
            data.frame(Info = "No samples to display. Add samples and click ‘Load Samples’."),
            options = list(dom = 't', paging = FALSE),
            rownames = FALSE
          )
        )
      }

      # --- defensive column handling ---
      ensure_cols <- function(df, cols, default = NA) {
        for (nm in cols) if (!nm %in% names(df)) df[[nm]] <- default
        df
      }
      mm <- ensure_cols(
        mm,
        c(
          "path", "facets_suite_version", "facets_qc_version",
          "default_fit_qc", "review_status", "reviewed_fit_facets_qc",
          "reviewed_fit_use_purity", "reviewed_fit_use_edited_cncf",
          "reviewer_set_purity", "reviewed_date"  # metadata_init_quick's name; a
        )                                          # mismatch here appends a 12th
      )                                            # column and shifts every header

      safe_bool <- function(x) {
        y <- suppressWarnings(as.logical(x))
        ifelse(is.na(y), FALSE, y)
      }
      mm$default_fit_qc               <- safe_bool(mm$default_fit_qc)
      mm$reviewed_fit_facets_qc       <- safe_bool(mm$reviewed_fit_facets_qc)
      mm$reviewed_fit_use_purity      <- safe_bool(mm$reviewed_fit_use_purity)
      mm$reviewed_fit_use_edited_cncf <- safe_bool(mm$reviewed_fit_use_edited_cncf)

      gicon <- function(x) as.character(icon(x, lib = "glyphicon"))

      # VM: repository + per-class best fit (with reviewer) + review state +
      # best-fit purity/ploidy, joined from the side table by PATH (a pair tag
      # can be loaded from two repositories at once) with match() so row order
      # (and DT row indices) stay those of mm.
      ex <- values$manifest_extra
      if (is_vm_mode() && !is.null(ex) && is.data.frame(ex) && nrow(ex) > 0) {
        ex <- ex[match(mm$path, ex$path), , drop = FALSE]
        fit_cell <- function(fit, who) {
          ifelse(is.na(fit) | !nzchar(fit), "\u2014",
                 ifelse(is.na(who) | !nzchar(who), fit, paste0(fit, " (", who, ")")))
        }
        badge <- function(state) {
          state <- ifelse(is.na(state) | !nzchar(state), "Unreviewed", state)
          cls <- c("Human best" = "success", "AutoQC best" = "info",
                   "Acceptable only" = "warning", "No fit" = "danger",
                   "No fit (auto-qc)" = "danger", "Unreviewed" = "default")[state]
          cls[is.na(cls)] <- "default"
          sprintf('<span class="label label-%s">%s</span>', cls, state)
        }
        out <- data.frame(
          sample_id     = mm$sample_id,
          repository    = ex$repository,
          review_status = mm$review_status,
          clinical      = fit_cell(ex$clinical_best_fit, ex$clinical_reviewed_by),
          research      = fit_cell(ex$research_best_fit, ex$research_reviewed_by),
          state         = badge(ex$review_state),
          purity        = round(suppressWarnings(as.numeric(ex$purity)), 3),
          ploidy        = round(suppressWarnings(as.numeric(ex$ploidy)), 2),
          reviewer_set_purity = mm$reviewer_set_purity,
          reviewed_date = mm$reviewed_date,
          stringsAsFactors = FALSE)
        return(DT::datatable(
          out,
          selection = list(mode = "single",
                           selected = if (is.null(values$dt_sel)) NULL else values$dt_sel),
          colnames = c("Sample ID (tag)", "Repository", "Review Status",
                       "Clinical Best Fit", "Research Best Fit", "Review state",
                       "Purity", "Ploidy", "Reviewer purity", "Date Reviewed"),
          options = list(pageLength = 20,
                         columnDefs = list(list(className = "dt-center", targets = 0:9))),
          rownames = FALSE,
          escape = FALSE
        ))
      }

      out <- mm
      drop_cols <- intersect(c("path", "facets_suite_version", "facets_qc_version"), names(out))
      out$default_fit_qc <- ifelse(out$default_fit_qc, gicon("ok"), gicon("remove"))
      out$reviewed_fit_facets_qc <- dplyr::case_when(
        is.na(out$review_status) | out$review_status == "Not reviewed" ~ "",
        TRUE ~ ifelse(out$reviewed_fit_facets_qc, gicon("ok"), gicon("remove"))
      )
      out$reviewed_fit_use_purity      <- ifelse(out$reviewed_fit_use_purity, gicon("ok-sign"), "")
      out$reviewed_fit_use_edited_cncf <- ifelse(out$reviewed_fit_use_edited_cncf, gicon("ok-sign"), "")
      out <- out[, setdiff(names(out), drop_cols), drop = FALSE]

      DT::datatable(
        out,
        selection = list(
          mode = "single",
          # Avoid %||% here; if values$dt_sel is NULL we pass NULL explicitly
          selected = if (is.null(values$dt_sel)) NULL else values$dt_sel
        ),
        colnames = c(
          "Sample ID (tag)", "# fits", "Default Fit", "Default Fit QC",
          "Review Status", "Reviewed Fit", "Reviewed Fit QC", "purity run only?",
          "edited.cncf.txt?", "Reviewer purity", "Date Reviewed"
        ),
        options = list(
          pageLength = 20,
          columnDefs = list(list(className = "dt-center", targets = 0:9))
        ),
        rownames = FALSE,
        escape = FALSE
      )
    }, error = function(e) {
      # Log and return a safe fallback so DT doesn't show “Ajax error”
      message("[datatable_samples] ERROR: ", conditionMessage(e))
      DT::datatable(
        data.frame(Error = "Failed to render Samples Manifest. See server logs for details."),
        options = list(dom = 't', paging = FALSE),
        rownames = FALSE
      )
    })
  })




  # Downloadable csv of selected dataset ----
  output$download_mapping_file <- downloadHandler(
    filename = function() {
      paste0('facets_mapping_file_', gsub(' |-|:', '_', Sys.time()), '.txt')
    },
    content = function(file) {

      elapsed_time = as.integer(difftime(Sys.time(), values$loaded_time, units = 'secs'))
      showModal(modalDialog( title = "Warning!",
                             paste0(elapsed_time,
                             " seconds have elapsed since reviews were loaded. To ensure capturing most recent reviews, ",
                             " load samples again from 'Load Samples' page")))

      write.table(values$manifest_metadata %>%
                  rowwise %>%
                  dplyr::mutate(has_reviewed_fit =
                           ifelse(review_status %in% c('reviewed_acceptable_fit','reviewed_best_fit'),
                                  T, F)) %>%
                  dplyr::mutate(run_type = ifelse(has_reviewed_fit & as.logical(reviewed_fit_use_purity),
                                                  'purity', 'hisens')) %>%
                  dplyr::mutate(fit_to_use = ifelse(has_reviewed_fit,
                                                    reviewed_fit_name, default_fit_name)) %>%
                  dplyr::mutate(cncf_file = paste0(path, '/', fit_to_use, '/', sample_id, '_', run_type, '.cncf',
                                                   ifelse(reviewed_fit_use_edited_cncf,
                                                          '.edited.txt', '.txt'))) %>%
                  select(-fit_to_use, -run_type, -has_reviewed_fit),
                file, row.names = F, quote=F, sep='\t')
    }
  )



  # Function to check if the given path is restricted
  is_restricted_path <- function(check_path) {
    # Check if the path contains any of the restricted paths
    any(sapply(restricted_paths, function(restricted) grepl(restricted, check_path)))
  }

  # Function to check if a given local path represents a remote file
  is_remote_file <- function(local_path) {
    if (is_vm_mode()) return(FALSE)  # no sshfs in VM

    # Get the mount information
    mount_df <- get_mount_info()

    # Check if the local path matches any of the local paths in the mount_df
    matched_row <- mount_df[
      vapply(
        mount_df$local_path,
        function(mount_local_path) {
          grepl(mount_local_path, local_path)
        },
        logical(1L)
      ),
      ,
      drop = FALSE
    ]


    # If matched_row is not empty, then the file represents a remote location
    return(nrow(matched_row) > 0)
  }

  # Function to get the remote path corresponding to a given local path
  get_remote_path <- function(local_path) {
    if (identical(Sys.getenv("FP_MODE", ""), "vm")) return(NULL)
    mount_df <- get_mount_info()
    matched_row <- mount_df[
      vapply(
        mount_df$local_path,
        function(mount_local_path) {
          grepl(mount_local_path, local_path)
        },
        logical(1L)
      ),
      ,
      drop = FALSE
    ]
    if (nrow(matched_row) > 0) {
      matched_local_path  <- matched_row$local_path[1]
      matched_remote_path <- matched_row$remote_path[1]
      return(gsub(matched_local_path, matched_remote_path, local_path))
    }
    NULL
  }

  get_local_path <- function(remote_path) {
    if (identical(Sys.getenv("FP_MODE", ""), "vm")) return(NULL)
    mount_df <- get_mount_info()
    matched_row <- mount_df[
      vapply(
        mount_df$remote_path,
        function(mount_remote_path) {
          grepl(mount_remote_path, remote_path)
        },
        logical(1L)
      ),
      ,
      drop = FALSE
    ]
    if (nrow(matched_row) > 0) {
      matched_remote_path <- matched_row$remote_path[1]
      matched_local_path  <- matched_row$local_path[1]
      return(gsub(matched_remote_path, matched_local_path, remote_path))
    }
    NULL
  }



  get_personal_path <- function(local_path) {
    # Get the personal storage base path from session_data
    personal_storage_path <- session_data$personal_storage_path

    # Ensure the personal storage path ends with a single trailing slash
    personal_storage_path <- sub("/+$", "", personal_storage_path)  # Remove any trailing slashes first

    # Extract the final directory name from the local_path
    final_directory_name <- basename(local_path)

    # Construct the full personal path
    personal_path <- file.path(personal_storage_path, final_directory_name)

    # Ensure the final path ends with a trailing slash
    personal_path <- paste0(personal_path, "/")

    return(personal_path)
  }

  get_remote_path_from_personal <- function(path_or_personal) {
    # Ensure the mapping file exists
    personal_repo_meta_file <- fp_personal_path()
    if (!file.exists(personal_repo_meta_file)) {
      create_personal_storage_file()
    }

    # Read mapping
    df_personal <- read.table(
      personal_repo_meta_file,
      sep = "\t", header = TRUE, stringsAsFactors = FALSE,
      na.strings = "", fill = TRUE
    )

    # Determine the personal path:
    # - If the arg is already under the personal root, use it directly
    # - Otherwise, derive the personal path from the provided sample path
    personal_root <- session_data$personal_storage_path %||% ""
    if (nzchar(personal_root) && startsWith(path_or_personal, personal_root)) {
      personal_path <- path_or_personal
    } else {
      personal_path <- get_personal_path(path_or_personal)
    }

    # Normalize trailing slash for comparison
    norm <- function(x) sub("/+$", "/", x)
    personal_path <- norm(personal_path)

    if (nrow(df_personal) == 0 || !"Personal" %in% names(df_personal)) return(NULL)

    rows <- which(norm(df_personal$Personal) == personal_path)
    if (length(rows) == 0) {
      # Silent miss; just return NULL (no noisy prints)
      return(NULL)
    }

    # Return the Local (i.e., repository/local) path that maps to this personal path
    df_personal$Local[rows[1]]
  }





  library(shiny)
  library(shinyjs)

  create_personal_storage_file <- function()
  {
    # Define the path to the personal repo meta file
    personal_repo_meta_file <- path.expand(fp_personal_path())

    # Check if the file exists; if not, create it
    if (!file.exists(personal_repo_meta_file)) {
      # Initialize an empty data frame with just the headers
      df <- data.frame(
        Remote = character(),
        Local = character(),
        Personal = character(),
        stringsAsFactors = FALSE
      )

      # Write the data frame with only headers to the file in tab-delimited format
      write.table(df, file = personal_repo_meta_file, sep = "\t", row.names = FALSE, col.names = TRUE)
    }
  }


  observeEvent(input$storageType, {

    if (ignore_storage_change()) {
      # Reset the flag and exit the observer without running handleSampleChange
      ignore_storage_change(FALSE)
      return()
    }
    ignore_storage_change(TRUE)

    # Get the selected sample path from values$manifest_metadata
    row <- manifest_row_for(input$selectInput_selectSample, values$loaded_path)
    selected_sample_path <- if (is.null(row)) "" else as.character(row$path[1])

    # Check if selected_sample_path is empty or NULL, and return if it is
    if (is.null(selected_sample_path) || selected_sample_path == "") {
      #print("Selected sample path is empty or NULL. Exiting function.")
      return()
    }

    # Check if storageType is Personal (FALSE) and if personal_storage_path is empty
    if (!input$storageType && session_data$personal_storage_path == "") {
      showNotification("Invalid personal repository configuration.", type = "error")

      # Set the value of storageType back to TRUE (Remote)
      updateSwitchInput(session, "storageType", value = TRUE)

      return()  # Exit function after resetting the storageType
    }

    #session_data$personal_storage_path

    if (input$storageType) {
      #print("Storage Type is set to Remote")

      # Get the personal path using the selected sample path
      personal_path <- get_personal_path(selected_sample_path)

      # Define the path to the personal repo meta file
      personal_repo_meta_file <- file.path(fp_personal_path())

      # Check if the .fp_personal.dat file exists
      if (file.exists(personal_repo_meta_file)) {
        # Read the .fp_personal.dat file
        df <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

        # Check if the personal path exists in the data frame
        existing_row <- which(df$Personal == personal_path)

        if (length(existing_row) > 0) {
          # Update the manifest metadata to local paths
          update_manifest_metadata_to_local(personal_path)

          # Update the text area and trigger the input message
          paths_list <- values$manifest_metadata$path
          updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(paths_list, collapse = "\n"))
          session$sendInputMessage("button_samplesInput", list(value = "trigger"))

          # Get the selected sample again after updating the manifest metadata
          selected_sample <- paste(unlist(values$manifest_metadata[input$datatable_samples_rows_selected, 1]), collapse = "")
          selected_sample_path <- paste(unlist(values$manifest_metadata$path[values$manifest_metadata$sample_id %in% selected_sample]), collapse = "")

          if (!skipSampleChange()) {
            handleSampleChange()
          }
        } else {
          print("No matching personal path found in .fp_personal.dat for switching to Remote")
        }
      } else {
        print(".fp_personal.dat file does not exist. Cannot switch to Remote.")
      }

    } else {
      #print("Storage Type is set to Personal")

      # Get the personal path using the selected sample path
      personal_path <- get_personal_path(selected_sample_path)

      # Get the remote path using the selected sample path
      remote_path <- get_remote_path(selected_sample_path)

      # Define the path to the personal repo meta file
      personal_repo_meta_file <- file.path(fp_personal_path())

      # Check if the file exists; if not, create it
      if (!file.exists(personal_repo_meta_file)) {

        # Initialize the data frame with the first entry
        df <- data.frame(
          Remote = remote_path,
          Local = selected_sample_path,
          Personal = personal_path,
          stringsAsFactors = FALSE
        )

        # Write the data frame to the file in tab-delimited format
        write.table(df, file = personal_repo_meta_file, sep = "\t", row.names = FALSE, col.names = TRUE)
      }

      # Read the .fp_personal.dat file (whether it was just created or already existed)
      df <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

      # Check if the personal path already exists in the data frame
      existing_row <- which(df$Personal == personal_path)

      if (length(existing_row) > 0) {
        # If the personal path exists, update the Remote and Local paths if they have changed
        #print("Personal path exists, updating Remote and Local paths if needed")

        # Check if remote_path and selected_sample_path are valid
        if (!is.null(remote_path) && nzchar(remote_path) &&
            !is.null(selected_sample_path) && nzchar(selected_sample_path)) {

          if (df$Remote[existing_row] != remote_path || df$Local[existing_row] != selected_sample_path) {
            df$Remote[existing_row] <- remote_path
            df$Local[existing_row] <- selected_sample_path
            #print("Updated existing entry in .fp_personal.dat")
          }
        } else {
          print("Error: remote_path or selected_sample_path is invalid.")
        }
      } else {
        # If the personal path does not exist, add a new entry

        new_entry <- data.frame(
          Remote = remote_path,
          Local = selected_sample_path,
          Personal = personal_path,
          stringsAsFactors = FALSE
        )

        # Add the new entry to the data frame
        df <- rbind(df, new_entry)
      }

      # Remove any rows with NA in all columns (just in case)
      df <- df[complete.cases(df), ]

      # Write the updated data frame back to the file
      write.table(df, file = personal_repo_meta_file, sep = "\t", row.names = FALSE, col.names = TRUE, quote = FALSE)

      # Ensure the personal directory exists
      if (!dir.exists(personal_path)) {
        dir.create(personal_path, recursive = TRUE)
        #print(paste("Created directory:", personal_path))  # Debugging message
      }

      # Get the list of directories in the personal storage path
      directories <- list.dirs(session_data$personal_storage_path, full.names = TRUE, recursive = FALSE)

      # Check if there are 50 or more directories
      if (length(directories) >= 50) {
        # Display a modal error message
        showModal(modalDialog(
          title = "Error",
          "Your personal repository is at maximum capacity. ",
          easyClose = TRUE,
          footer = modalButton("OK")
        ))
        shinyWidgets::updateSwitchInput(session, "storageType", value = TRUE)
        return()  # Exit the observer since no further action should be taken
      }

      # Get the list of files in the selected_sample_path directory, ignoring .dat.gz files
      files_to_copy <- list.files(selected_sample_path, full.names = TRUE, recursive = TRUE)
      files_to_copy <- files_to_copy[!grepl("\\.dat\\.gz$", files_to_copy)]

      # Use a progress bar to show the copying process
      shiny::withProgress(message = 'Copying new files...', value = 0, {
        total_files <- length(files_to_copy)
        files_copied <- 0
        if (total_files > 0) {
          for (i in seq_along(files_to_copy)) {
            # Construct the destination path for the file
            destination_file <- file.path(personal_path, sub(selected_sample_path, "", files_to_copy[i]))

            # Only copy the file if it doesn't already exist at the destination
            if (!file.exists(destination_file)) {
              dir.create(dirname(destination_file), recursive = TRUE, showWarnings = FALSE)
              file.copy(files_to_copy[i], destination_file)
              files_copied <- files_copied + 1
            }
            incProgress(1 / total_files)
          }
          #print(paste("Copied", files_copied, "new files to:", personal_path))
        } else {
          print("No files to copy.")
        }
      })

      #print(paste("Personal Path:", personal_path))

      # Update manifest metadata using the new personal path
      update_manifest_metadata(personal_path)

      paths_list <- values$manifest_metadata$path
      updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(paths_list, collapse = "\n"))
      session$sendInputMessage("button_samplesInput", list(value = "trigger"))

      # Get the selected sample again after updating the manifest metadata
      selected_sample <- paste(unlist(values$manifest_metadata[input$datatable_samples_rows_selected, 1]), collapse = "")
      selected_sample_path <- paste(unlist(values$manifest_metadata$path[values$manifest_metadata$sample_id %in% selected_sample]), collapse = "")

      if (!skipSampleChange()) {
        handleSampleChange()
      }

    }
    ignore_storage_change(FALSE)
  })

  observeEvent(input$storageType_compare, {
    if (ignore_storage_change_compare()) {
      # Reset the flag and exit the observer without running handleSampleChange
      ignore_storage_change_compare(FALSE)
      return()
    }
    ignore_storage_change_compare(TRUE)
    #print("ToggleStorage2")

    # Get the selected sample path from values$manifest_metadata
    row <- manifest_row_for(input$selectInput_selectSample_compare, values$loaded_path_compare)
    selected_sample_path <- if (is.null(row)) "" else as.character(row$path[1])

    # Check if selected_sample_path is empty or NULL, and return if it is
    if (is.null(selected_sample_path) || selected_sample_path == "") {
      #print("Selected sample path is empty or NULL. Exiting function.")
      return()
    }

    # Check if storageType is Personal (FALSE) and if personal_storage_path is empty
    if (!input$storageType_compare && session_data$personal_storage_path == "") {
      showNotification("Invalid personal repository configuration.", type = "error")

      # Set the value of storageType back to TRUE (Remote)
      updateSwitchInput(session, "storageType_compare", value = TRUE)

      return()
    }


    if (input$storageType_compare) {
      #print("Storage Type is set to Remote")

      # Get the personal path using the selected sample path
      personal_path <- get_personal_path(selected_sample_path)

      # Define the path to the personal repo meta file
      personal_repo_meta_file <- file.path(fp_personal_path())

      # Check if the .fp_personal.dat file exists
      if (file.exists(personal_repo_meta_file)) {
        # Read the .fp_personal.dat file
        df <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

        # Check if the personal path exists in the data frame
        existing_row <- which(df$Personal == personal_path)

        if (length(existing_row) > 0) {
          # Update the manifest metadata to local paths
          update_manifest_metadata_to_local(personal_path)

          # Update the text area and trigger the input message
          paths_list <- values$manifest_metadata$path
          updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(paths_list, collapse = "\n"))
          session$sendInputMessage("button_samplesInput", list(value = "trigger"))

          # Get the selected sample again after updating the manifest metadata
          selected_sample <- paste(unlist(values$manifest_metadata[input$datatable_samples_rows_selected, 1]), collapse = "")
          selected_sample_path <- paste(unlist(values$manifest_metadata$path[values$manifest_metadata$sample_id %in% selected_sample]), collapse = "")

          if (!skipSampleChange()) {
            handleSampleChange_compare()
          }
        } else {
          print("No matching personal path found in .fp_personal.dat for switching to Remote")
        }
      } else {
        print(".fp_personal.dat file does not exist. Cannot switch to Remote.")
      }

    } else {
      #print("Storage Type is set to Personal")

      # Get the personal path using the selected sample path
      personal_path <- get_personal_path(selected_sample_path)

      # Get the remote path using the selected sample path
      remote_path <- get_remote_path(selected_sample_path)

      # Define the path to the personal repo meta file
      personal_repo_meta_file <- file.path(fp_personal_path())

      # Check if the file exists; if not, create it
      if (!file.exists(personal_repo_meta_file)) {

        # Initialize the data frame with the first entry
        df <- data.frame(
          Remote = remote_path,
          Local = selected_sample_path,
          Personal = personal_path,
          stringsAsFactors = FALSE
        )

        # Write the data frame to the file in tab-delimited format
        write.table(df, file = personal_repo_meta_file, sep = "\t", row.names = FALSE, col.names = TRUE)
      }

      # Read the .fp_personal.dat file (whether it was just created or already existed)
      df <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

      # Check if the personal path already exists in the data frame
      existing_row <- which(df$Personal == personal_path)

      if (length(existing_row) > 0) {
        # If the personal path exists, update the Remote and Local paths if they have changed
        #print("Personal path exists, updating Remote and Local paths if needed")

        # Check if remote_path and selected_sample_path are valid
        if (!is.null(remote_path) && nzchar(remote_path) &&
            !is.null(selected_sample_path) && nzchar(selected_sample_path)) {

          if (df$Remote[existing_row] != remote_path || df$Local[existing_row] != selected_sample_path) {
            df$Remote[existing_row] <- remote_path
            df$Local[existing_row] <- selected_sample_path
            #print("Updated existing entry in .fp_personal.dat")
          }
        } else {
          print("Error: remote_path or selected_sample_path is invalid.")
        }
      } else {
        # If the personal path does not exist, add a new entry
        #print("Adding new entry to .fp_personal.dat")

        new_entry <- data.frame(
          Remote = remote_path,
          Local = selected_sample_path,
          Personal = personal_path,
          stringsAsFactors = FALSE
        )

        # Add the new entry to the data frame
        df <- rbind(df, new_entry)
      }

      # Remove any rows with NA in all columns (just in case)
      df <- df[complete.cases(df), ]

      # Write the updated data frame back to the file
      write.table(df, file = personal_repo_meta_file, sep = "\t", row.names = FALSE, col.names = TRUE, quote = FALSE)

      # Ensure the personal directory exists
      if (!dir.exists(personal_path)) {
        dir.create(personal_path, recursive = TRUE)
        #print(paste("Created directory:", personal_path))
      }

      # Get the list of directories in the personal storage path
      directories <- list.dirs(session_data$personal_storage_path, full.names = TRUE, recursive = FALSE)

      # Check if there are 50 or more directories
      if (length(directories) >= 50) {
        # Display a modal error message
        showModal(modalDialog(
          title = "Error",
          "Your personal repository is at maximum capacity. ",
          easyClose = TRUE,
          footer = modalButton("OK")
        ))
        shinyWidgets::updateSwitchInput(session, "storageType_compare", value = TRUE)
        return()  # Exit the observer since no further action should be taken
      }

      # Get the list of files in the selected_sample_path directory, ignoring .dat.gz files
      files_to_copy <- list.files(selected_sample_path, full.names = TRUE, recursive = TRUE)
      files_to_copy <- files_to_copy[!grepl("\\.dat\\.gz$", files_to_copy)]

      # Use a progress bar to show the copying process
      shiny::withProgress(message = 'Copying new files...', value = 0, {
        total_files <- length(files_to_copy)
        files_copied <- 0
        if (total_files > 0) {
          for (i in seq_along(files_to_copy)) {
            # Construct the destination path for the file
            destination_file <- file.path(personal_path, sub(selected_sample_path, "", files_to_copy[i]))

            # Only copy the file if it doesn't already exist at the destination
            if (!file.exists(destination_file)) {
              dir.create(dirname(destination_file), recursive = TRUE, showWarnings = FALSE)
              file.copy(files_to_copy[i], destination_file)
              files_copied <- files_copied + 1
            }
            incProgress(1 / total_files)
          }
          #print(paste("Copied", files_copied, "new files to:", personal_path))
        } else {
          print("No files to copy.")
        }
      })

      #print(paste("Personal Path:", personal_path))

      # Update manifest metadata using the new personal path
      update_manifest_metadata(personal_path)

      paths_list <- values$manifest_metadata$path
      updateTextAreaInput(session, "textAreaInput_samplesInput_compare", value = paste(paths_list, collapse = "\n"))
      session$sendInputMessage("button_samplesInput", list(value = "trigger"))

      # Get the selected sample again after updating the manifest metadata
      selected_sample <- paste(unlist(values$manifest_metadata[input$datatable_samples_rows_selected, 1]), collapse = "")
      selected_sample_path <- paste(unlist(values$manifest_metadata$path[values$manifest_metadata$sample_id %in% selected_sample]), collapse = "")

      if (!skipSampleChange()) {
        handleSampleChange_compare()
      }
    }
    ignore_storage_change_compare(FALSE)
  })


  update_manifest_metadata <- function(personal_path) {
    #print("Updating manifest metadata with personal paths")

    # Ensure the .fp_personal.dat file exists
    personal_repo_meta_file <- file.path(fp_personal_path())
    if (!file.exists(personal_repo_meta_file)) {
      create_personal_storage_file()
      #stop(".fp_personal.dat file does not exist. Cannot update manifest metadata.")
    }

    # Read the .fp_personal.dat file into a data frame
    df_personal <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

    # Find the row in .fp_personal.dat where Personal matches the provided personal_path
    matching_row <- df_personal[df_personal$Personal == personal_path, ]

    if (nrow(matching_row) == 0) {
      print(paste("No matching personal path found in .fp_personal.dat for", personal_path))
      return()
    }

    # Get the corresponding Local path
    local_path <- matching_row$Local

    # Get the current manifest metadata
    manifest_metadata <- values$manifest_metadata

    # Find and update the manifest path where it matches the Local path
    for (i in seq_len(nrow(manifest_metadata))) {
      if (manifest_metadata$path[i] == local_path) {
        # Replace the local path with the personal path
        manifest_metadata$path[i] <- personal_path
        #print(paste("Replaced", local_path, "with", personal_path))
      }
    }

    # Update the values$manifest_metadata with the modified data
    values$manifest_metadata <- manifest_metadata

    #print("Updated manifest metadata:")
    #print(values$manifest_metadata)
  }


  update_manifest_metadata_to_local <- function(personal_path) {
    #print("Updating manifest metadata with local paths")

    # Ensure the .fp_personal.dat file exists
    personal_repo_meta_file <- file.path(fp_personal_path())
    if (!file.exists(personal_repo_meta_file)) {
      create_personal_storage_file()
      #stop(".fp_personal.dat file does not exist. Cannot update manifest metadata.")
    }

    # Read the .fp_personal.dat file into a data frame
    df_personal <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE, stringsAsFactors = FALSE, na.strings = "", fill = TRUE)

    # Find the row in .fp_personal.dat where Personal matches the provided personal_path
    matching_row <- df_personal[df_personal$Personal == personal_path, ]

    if (nrow(matching_row) == 0) {
      print(paste("No matching personal path found in .fp_personal.dat for", personal_path))
      return()
    }

    # Get the corresponding Local path
    local_path <- matching_row$Local

    # Get the current manifest metadata
    manifest_metadata <- values$manifest_metadata

    # Find and update the manifest path where it matches the Personal path
    for (i in seq_len(nrow(manifest_metadata))) {
      if (manifest_metadata$path[i] == personal_path) {
        # Replace the personal path with the local path
        manifest_metadata$path[i] <- local_path
        #print(paste("Replaced", personal_path, "with", local_path))
      }
    }

    # Update the values$manifest_metadata with the modified data
    values$manifest_metadata <- manifest_metadata

    #print("Updated manifest metadata:")
    #print(values$manifest_metadata)
  }




  # VM-only UI enforcement: lock refit to Iris and hide storage-type toggles
  observe({
    if (!is_vm_mode()) {
      return()
    }

    # Force refit to use remote/Iris and keep it locked there
    shinyWidgets::updateSwitchInput(
      session,
      "use_remote_refit_switch",
      value = TRUE,
      onLabel = "Iris",
      offLabel = "Local"
    )
    session_data$session_remote_refit <- TRUE
    shinyjs::show("remote_refit_options")
    shinyjs::disable("use_remote_refit_switch")

    # Hide review-fits storage-type toggles
    shinyjs::hide("storageTypeDiv")
    shinyjs::hide("storageTypeDiv_compare")
  })

  # Lock the Execute-On switch to Iris in VM mode
  observeEvent(input$use_remote_refit_switch, ignoreInit = TRUE, {
    if (is_vm_mode()) {
      # If user tries to turn it OFF, snap it back to ON
      if (!isTRUE(input$use_remote_refit_switch)) {
        shinyWidgets::updateSwitchInput(
          session,
          "use_remote_refit_switch",
          value = TRUE
        )
      }
    }
  })



  # Open one manifest row in Review Fits. Called on a row click and by the VM
  # deep-link autoload (?sample=...), which has no client-side row selection.
  # ---- Read-only repositories (Whole Exome) --------------------------------
  # Users cannot change a sample in a read-only repository: the refit, review
  # and segment-edit handlers refuse before any other check, and the controls
  # are hidden. Access level is irrelevant. The app's own load-time bookkeeping
  # (facets_review.manifest / facets_qc.txt) is not affected.
  read_only_block <- function(what) {
    if (!is_read_only_path(values$loaded_path)) return(FALSE)
    showNotification(paste0(what, " are disabled: ",
                            repository_label_for_path(values$loaded_path, get_vm_repositories()),
                            " samples are read-only."), type = "error", duration = 6)
    TRUE
  }
  observe({
    req(is_vm_mode())
    ro <- is_read_only_path(values$loaded_path)
    shinyjs::toggle("fitPanel", condition = !ro)
    shinyjs::toggle("wellPanel_addReview", condition = !ro)
    shinyjs::toggle("div_readOnlyRepoNote", condition = ro)
    shinyjs::toggle("div_readOnlyRepoNote_review", condition = ro)
  })

  # ---- Associated samples ---------------------------------------------------
  # The same specimen in the other repositories (IMPACT <-> 2n <-> Whole Exome).
  associated_samples <- reactive({
    req(is_vm_mode(), values$loaded_path)
    tryCatch(
      find_associated_samples(values$loaded_path, get_vm_repositories(), load_wes_tracker()),
      error = function(e) {
        message("[FP] associated-sample lookup failed: ", conditionMessage(e))
        NULL
      })
  })
  output$ui_associatedSamples <- renderUI({
    a <- associated_samples()
    if (is.null(a) || nrow(a) == 0) return(NULL)
    several <- a$label %in% a$label[duplicated(a$label)]
    div(style = "margin-top:8px;",
        h5(strong("Associated Samples:"), style = "margin-bottom:2px;"),
        div(style = "font-size:8pt; margin-bottom:4px; word-break:break-all;",
            lapply(unique(a$sample_id), function(id) div(id))),
        lapply(seq_len(nrow(a)), function(i) {
          tags$button(
            type = "button", class = "btn btn-default",
            style = "height:28px;font-size:8pt;color:darkblue;display:block;margin-bottom:3px;",
            onclick = sprintf("Shiny.setInputValue('assoc_open', %d, {priority: 'event'})", i),
            icon("exchange-alt"),
            paste0("View ", a$label[i], if (several[i]) paste0(" (", a$sample_id[i], ")") else ""))
        }))
  })
  observeEvent(input$assoc_open, {
    a <- associated_samples()
    i <- suppressWarnings(as.integer(input$assoc_open))
    if (is.null(a) || length(i) != 1 || is.na(i) || i < 1 || i > nrow(a)) return()
    target <- sub('/+$', '', a$path[i])
    # A 2n association is the pair dir; the manifest holds its class subtree.
    row_of <- function() {
      mm <- values$manifest_metadata
      if (is.null(mm) || nrow(mm) == 0) return(NA_integer_)
      p <- sub('/+$', '', mm$path)
      which(p == target | startsWith(p, paste0(target, "/")))[1]
    }
    row <- row_of()
    if (is.na(row)) {
      current <- unlist(strsplit(input$textAreaInput_samplesInput %||% "", "[,\t \n]+"))
      current <- current[nzchar(current)]
      # The text area may be stale or empty (deep link); keep what is loaded.
      loaded <- if (is.null(values$manifest_metadata)) character() else values$manifest_metadata$path
      all_paths <- paste(unique(c(current, loaded, target)), collapse = "\n")
      updateTextAreaInput(session, "textAreaInput_samplesInput", value = all_paths)
      load_samples_text(all_paths)
      row <- row_of()
    }
    if (is.na(row)) {
      showNotification(paste("Could not load", a$sample_id[i]), type = "error", duration = 6)
      return()
    }
    message(sprintf("[FP] session %s ASSOCIATED open %s (%s)", session$token, a$sample_id[i], a$repo_key[i]))
    open_manifest_row(row)
  })

  open_manifest_row <- function(row) {

    skipSampleChange(TRUE)

    selected_sample = paste(unlist(values$manifest_metadata[row,1]), collapse="")
    selected_sample_path = paste(unlist(values$manifest_metadata[row,2]), collapse="")
    selected_sample_num_fits = values$manifest_metadata[row,4]

    # VM: do not do any mount/mapping logic — just use the path as-is
    if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
      # Navigate to Review Fits (keep this tab id consistent across app)
      updateNavbarPage(session, "navbarPage1", selected = "tabPanel_reviewFits")
      updateTabsetPanel(session, "reviewTabsetPanel", selected = "png_image_tabset")

      # Load runs directly from the provided path (no mapping in VM)
      progress <- shiny::Progress$new(min = 1, max = 4)
      on.exit(progress$close(), add = TRUE)
      progress$set(message = "Loading data", value = 1)

      values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress, FALSE)
      values$sample_runs_compare <- values$sample_runs
      # The compare pane starts on the same sample/class, so mirror its 2n state.
      values$is_2n_compare      <- values$is_2n
      values$fit_class_compare  <- values$fit_class
      values$pair_paths_compare <- values$pair_paths

      if (is.null(values$sample_runs) || nrow(values$sample_runs) == 0) {
        showModal(modalDialog(
          title = "No runs detected",
          paste0(
            "Could not find any runs under:\n\n",
            selected_sample_path,
            "\n\nCheck that the path contains FACETS outputs and a facets_review.manifest."
          ),
          easyClose = TRUE
        ))
        return(NULL)
      }

      # Update review status table (args: sample_id, sample_path, runs_df)
      refresh_review_status(selected_sample, selected_sample_path, values$sample_runs)

      # ----------- Populate the dropdowns (this fixes the empty selects) -----------
      # All sample ids from the current manifest table
      mm <- values$manifest_metadata
      filtered_sample_id <- mm$sample_id[!is.na(mm$sample_id) & nzchar(mm$sample_id)]
      sample_keys <- sample_choice_keys(filtered_sample_id)
      selected_key <- sample_choice_for_path(selected_sample_path, selected_sample)

      updateSelectInput(
        session, "selectInput_selectSample",
        choices  = as.list(sample_keys),
        selected = selected_key
      )
      updateSelectInput(
        session, "selectInput_selectSample_compare",
        choices  = as.list(sample_keys),
        selected = selected_key
      )

      # Fit choices from the loaded runs
      # Rule 15: ultra fits are view-only and never appear in a fit dropdown.
      fit_names   <- unique(fit_choices_for_pane(values$sample_runs))
      fit_choices <- as.list(c("Not selected", fit_names))
      default_sel <- if ("default" %in% fit_names) "default" else "Not selected"

      updateSelectInput(
        session, "selectInput_selectFit",
        choices  = fit_choices,
        selected = default_sel
      )
      updateSelectInput(
        session, "selectInput_selectFit_compare",
        choices  = fit_choices,
        selected = default_sel
      )

      # Keep internal “current selection” mirrors in sync (if you use them later)
      values$show_fit         <- default_sel
      values$show_fit_compare <- default_sel

      # Prevent any legacy mount logic from executing below in this observer
      matched_row <- data.frame()

      # Default to REMOTE in VM
      shinyWidgets::updateSwitchInput(session, "storageType", value = TRUE)
      shinyWidgets::updateSwitchInput(session, "storageType_compare", value = TRUE)

      finalize_pane_2n("main")
      finalize_pane_2n("compare")
      sync_fit_type_choices("main")
      sync_fit_type_choices("compare")

      skipSampleChange(FALSE)

      return(NULL)
    }




    if (selected_sample_num_fits == 0) {
      showModal(modalDialog( title = "No fits found for this sample",
                             "Path to this sample may be incorrect. " ))
      return(NULL)  # print some kind of error and exit;
    }

    updateNavbarPage(session, "navbarPage1", selected = "tabPanel_reviewFits")
    updateTabsetPanel(session, "reviewTabsetPanel", selected = "png_image_tabset")
    progress <- shiny::Progress$new()
    on.exit(progress$close())
    progress$set(message = "Loading FACETS runs for the selected sample:", value = 0)

    #print("LoadingSample")

    if (!identical(Sys.getenv("FP_MODE", ""), "vm") &&
        is.null(attr(values$sample_runs, "vm_loaded"))) {

      # (keep your existing mount logic as-is)
      mount_df <- get_mount_info()
      print(mount_df)
      matched_row <- mount_df[sapply(mount_df$local_path, function(local_path) {
        grepl(local_path, selected_sample_path)
      }), ]

      if (nrow(matched_row) > 0) {
        if (is_restricted_path(matched_row$remote_path)) {
          if (session_data$password_valid == 1 || !is_remote_file(selected_sample_path)) {
            showNotification("You are authorized to make changes to this sample.", type = "message")
          } else {
            showNotification("You are not authorized to perform refits or reviews for this sample. Authenticate on the session tab to unlock.", type = "error")
          }
        }
        values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress, FALSE)
        values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress, FALSE)
      } else {
        showNotification("You are authorized to make changes to this sample.", type = "message")
        values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress)
        values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress)
      }
    }


    #print("matchedRows")

    #Hide/show refit box when necessary.
    observe({
      if (values$has_both == 1 &&
          !is.null(values$sample_runs) &&
          nrow(values$sample_runs) > 0) {

        shinyjs::show("fitPanel")

        if (is_vm_mode()) {
          # VM mode: always remote, keep toggle ON, show options, and lock the switch
          shinyWidgets::updateSwitchInput(
            session,
            "use_remote_refit_switch",
            value = TRUE
          )

          session_data$session_remote_refit <- TRUE

          shinyjs::show("use_remote_refit_switch")
          shinyjs::show("remote_refit_options")
          shinyjs::disable("use_remote_refit_switch")

        } else {
          # Legacy (non-VM): original behaviour, switch enabled
          use_remote <- isTRUE(session_data$session_remote_refit)

          shinyWidgets::updateSwitchInput(
            session,
            "use_remote_refit_switch",
            value = use_remote
          )

          shinyjs::show("use_remote_refit_switch")
          shinyjs::enable("use_remote_refit_switch")

          if (use_remote) {
            shinyjs::show("remote_refit_options")
          } else {
            shinyjs::hide("remote_refit_options")
          }
        }
      } else {
        shinyjs::hide("fitPanel")
      }
    })










    #print("matchRow2")

    if (nrow(matched_row) > 0) {
      # Check if the remote_path contains "/juno/work/"
      if (is_restricted_path(matched_row$remote_path)) {
        if (session_data$password_valid == 1 || !is_remote_file(selected_sample_path)) {
          showNotification("You are authorized to make changes to this sample.", type = "message")
        } else {
          showNotification("You are not authorized to perform refits or reviews for this sample. Authenticate on the session tab to unlock.", type = "error")
        }
      }
      values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress, FALSE)
      values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress, FALSE)
    } else {
      showNotification("You are authorized to make changes to this sample.", type = "message")
      values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress)
      values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress)
    }

    #print("matchRow3")

    output$verbatimTextOutput_runParams <- renderText({})
    output$verbatimTextOutput_runParams_compare <- renderText({})
    output$imageOutput_pngImage1 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)

    # update with review status
    refresh_review_status(selected_sample, selected_sample_path, values$sample_runs)

    ## get best fit if exists; other-wise default
    selected_run = values$sample_runs %>% filter(fit_name=='default') %>% head(n=1)

    if (nrow(values$sample_runs %>% filter(is_best_fit)) == 1) {
      selected_run = values$sample_runs %>% filter(is_best_fit) %>% head(n=1)
    } else {
      default_fit = manifest_default_fit(selected_sample, selected_sample_path)
      selected_run = values$sample_runs %>% filter(fit_name==default_fit) %>% head(n=1)
    }

    ## hack around reactive to toggle to selected_run$fit_name
    values$show_fit = ifelse(nrow(selected_run) == 0, 'Not selected', selected_run$fit_name)
    values$show_fit_compare = ifelse(nrow(selected_run) == 0, 'Not selected', selected_run$fit_name)

    ## bind to drop-down
    updateSelectInput(session, "selectInput_selectFit",
                      choices = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs))),
                      selected = ifelse (input$selectInput_selectFit == 'Not selected' & values$show_fit != 'Not selected',
                                         values$show_fit, 'Not selected')
    )

    updateSelectInput(session, "selectInput_selectFit_compare",
                      choices = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs_compare))),
                      selected = ifelse (input$selectInput_selectFit_compare == 'Not selected' & values$show_fit_compare != 'Not selected',
                                         values$show_fit_compare, 'Not selected')
    )


    # Filter out any NA or empty strings from the list of sample IDs
    filtered_sample_id <- values$manifest_metadata$sample_id[!is.na(values$manifest_metadata$sample_id) & values$manifest_metadata$sample_id != ""]
    sample_keys  <- sample_choice_keys(filtered_sample_id)
    selected_key <- sample_choice_for_path(selected_sample_path, selected_sample)

    # Update the selectInput with the filtered list of choices
    updateSelectInput(
      session,
      "selectInput_selectSample",
      choices = as.list(unlist(sample_keys)),
      selected = selected_key
    )

    updateSelectInput(
      session,
      "selectInput_selectSample_compare",
      choices = as.list(unlist(sample_keys)),
      selected = selected_key
    )

    updateSelectInput(session, "selectInput_selectBestFit",
                      choices = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs))),
                      selected = "Not selected"
    )

    set_default_countFile()


    if (nrow(selected_run) > 0) {
      updateTextInput(session, "textInput_newDipLogR", label = NULL, value = "")
      updateTextInput(session, "textInput_newPurityCval", label = NULL, value = selected_run$purity_run_cval)
      updateTextInput(session, "textInput_newHisensCval", label = NULL, value = selected_run$hisens_run_cval)
      updateTextInput(session, "textInput_newPurityMinNHet", label = NULL, value = selected_run$purity_run_nhet)
      updateTextInput(session, "textInput_newHisensMinNHet", label = NULL, value = selected_run$hisens_run_nhet)
      updateTextInput(session, "textInput_newSnpWindowSize", label = NULL, value = selected_run$purity_run_snp_nbhd)
      updateTextInput(session, "textInput_newNormalDepth", label = NULL, value = selected_run$purity_run_ndepth)
      updateSelectInput(session, "selectInput_newFacetsLib",
                        choices = as.list(values$config$facets_lib$version),
                        selected = selected_run$purity_run_version)
    }

    finalize_pane_2n("main")

    shinyjs::delay(2500, {  # Adding some delay here because if we turn this off too soon the sample input field is still updating and it will double-load data.
      skipSampleChange(FALSE)
    })
  }

  observeEvent(input$datatable_samples_rows_selected, {
    open_manifest_row(input$datatable_samples_rows_selected)
  })


  observeEvent(input$button_copyClipPath, {
    if (input$selectInput_selectFit == "Not selected"){
      return(NULL)
    }
    selected_run <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]
    clip <- pipe("pbcopy", "w")
    write.table(paste0(selected_run$path[1], "/", selected_run$fit_name[1], "/"),
                file=clip,
                quote=F,
                col.names=F,
                row.names=F,
                eol = '')
    close(clip)
  })

  observeEvent(input$link_advancedOptions, {
    shinyjs::toggleElement(id='wellPanel_advancedOptions')
  })


  observeEvent(input$selectInput_selectSample, {
    if (identical(Sys.getenv("FP_MODE", ""), "vm") || !skipSampleChange()) {
      handleSampleChange()
    }
  })

  # --- 2n class toggles -------------------------------------------------------
  # Swap the pane between a 2n pair's clinical and research subtrees. Both are
  # standard-shaped sample dirs, so the swap just reloads the pane through the
  # existing sample-change path with an explicit path.
  swap_fit_class <- function(pane, chosen) {
    is_cmp <- identical(pane, "compare")

    is_2n <- if (is_cmp) values$is_2n_compare else values$is_2n
    if (!isTRUE(is_2n)) return(invisible(NULL))

    pp  <- if (is_cmp) values$pair_paths_compare else values$pair_paths
    cur <- if (is_cmp) values$fit_class_compare else values$fit_class
    if (is.null(pp) || is.null(chosen)) return(invisible(NULL))

    # The only event filter: a toggle event naming the class already loaded
    # is ignored. Every programmatic push (finalize_pane_2n, the snap-back
    # below) pushes exactly that class, so none of them can trigger a reload
    # -- and there is no latch that a swallowed event could leave armed.
    target_class <- tolower(chosen)
    if (identical(target_class, cur)) return(invisible(NULL))

    target <- pp[[target_class]]
    if (is.null(target) || is.na(target) || !dir.exists(target)) {
      showNotification(paste0("No ", target_class, " data for this sample."),
                       type = "error", duration = 5)
      # Snap the toggle back to the class actually loaded.
      update_fit_class_buttons(
        if (is_cmp) "radioGroupButton_fitClass_compare" else "radioGroupButton_fitClass",
        selected = tools::toTitleCase(cur))
      return(invisible(NULL))
    }

    # Remember the fit being viewed so the same one can be re-selected in the
    # sibling class when it exists there (a class-specific refit may not).
    keep_fit <- if (is_cmp) input$selectInput_selectFit_compare else input$selectInput_selectFit

    if (is_cmp) handleSampleChange_compare(sample_path_override = target)
    else        handleSampleChange(sample_path_override = target)

    # handleSampleChange lands on 'Not selected' whenever a fit was already
    # selected, so re-select here: the same fit when the sibling class has it,
    # else the pane's best/default fit -- and say so, rather than leaving a
    # blank plot with no explanation.
    runs      <- if (is_cmp) values$sample_runs_compare else values$sample_runs
    sel_input <- if (is_cmp) "selectInput_selectFit_compare" else "selectInput_selectFit"
    if (!is.null(keep_fit) && keep_fit != "Not selected") {
      if (keep_fit %in% fit_choices_for_pane(runs)) {
        updateSelectInput(session, sel_input, selected = keep_fit)
      } else {
        fallback <- if (is_cmp) values$show_fit_compare else values$show_fit
        if (is.null(fallback) || is.na(fallback) || !nzchar(fallback)) fallback <- "Not selected"
        updateSelectInput(session, sel_input, selected = fallback)
        showNotification(sprintf("Fit '%s' has no %s counterpart; showing '%s'.",
                                 keep_fit, target_class, fallback),
                         type = "warning", duration = 6)
      }
    }

    # finalize_pane_2n already ran inside handleSampleChange.
    invisible(NULL)
  }

  observeEvent(input$radioGroupButton_fitClass, {
    swap_fit_class("main", input$radioGroupButton_fitClass)
  }, ignoreInit = TRUE)

  observeEvent(input$radioGroupButton_fitClass_compare, {
    swap_fit_class("compare", input$radioGroupButton_fitClass_compare)
  }, ignoreInit = TRUE)

  # Authorization can be gained (or lost) after a sample is already loaded, so
  # re-evaluate whether Ultra belongs in the run-type selector.
  observeEvent(session_data$password_valid, {
    sync_fit_type_choices("main")
    sync_fit_type_choices("compare")
  }, ignoreInit = TRUE)



  handleSampleChange <- function(sample_path_override = NULL) {
    # Figure out the selected sample + path from the manifest table. One row:
    # a tag loaded from two repositories used to have its two paths pasted
    # together into one nonexistent path.
    row <- manifest_row_for(input$selectInput_selectSample, values$loaded_path)
    selected_sample <- if (is.null(row)) "" else as.character(row$sample_id[1])
    # The override is how the 2n class toggle reloads the pane from the sibling
    # subtree; with the default NULL the path comes from the manifest row.
    selected_sample_path <- if (!is.null(sample_path_override)) {
      sample_path_override
    } else if (is.null(row)) "" else as.character(row$path[1])

    # Always (re)load runs for the newly selected sample
    progress <- shiny::Progress$new(); on.exit(progress$close(), add = TRUE)
    progress$set(message = "Loading FACETS runs for the selected sample:", value = 0)

    if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
      # VM: load directly, no mount/mapping
      values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress, FALSE)
    } else {
      # Local: preserve mount/mapping behavior
      mount_df <- get_mount_info()
      hit_idx <- vapply(
        mount_df$local_path,
        function(local_path) grepl(local_path, selected_sample_path, fixed = TRUE),
        logical(1)
      )
      matched_row <- mount_df[hit_idx, , drop = FALSE]

      if (nrow(matched_row) > 0) {
        values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress, FALSE)
      } else {
        values$sample_runs <- load_runs_for_pane("main", selected_sample, selected_sample_path, progress)
      }
    }

    # If no runs, stop gracefully
    if (is.null(values$sample_runs) || nrow(values$sample_runs) == 0) return(NULL)

    # Keep storage type switch in a sane state (personal mapping file may be absent)
    personal_repo_meta_file <- file.path(fp_personal_path())
    if (!file.exists(personal_repo_meta_file)) {
      create_personal_storage_file()
      shinyWidgets::updateSwitchInput(session, "storageType", value = TRUE)
    } else {
      df_personal <- read.table(personal_repo_meta_file, sep = "\t", header = TRUE,
                                stringsAsFactors = FALSE, na.strings = "", fill = TRUE)
      in_personal <- selected_sample_path %in% df_personal$Personal
      shinyWidgets::updateSwitchInput(session, "storageType", value = !isTRUE(in_personal == TRUE))
    }

    # Update review status & UI
    refresh_review_status(selected_sample, selected_sample_path, values$sample_runs)

    # Choose a starting fit (best > default > Not selected)
    selected_run <- values$sample_runs %>% dplyr::filter(fit_name == "default") %>% head(n = 1)
    if (nrow(values$sample_runs %>% dplyr::filter(is_best_fit)) == 1) {
      selected_run <- values$sample_runs %>% dplyr::filter(is_best_fit) %>% head(n = 1)
    } else {
      default_fit <- manifest_default_fit(selected_sample, selected_sample_path)
      selected_run <- values$sample_runs %>% dplyr::filter(fit_name == default_fit) %>% head(n = 1)
    }

    values$show_fit <- ifelse(nrow(selected_run) == 0, "Not selected", selected_run$fit_name)

    updateSelectInput(
      session, "selectInput_selectFit",
      choices  = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs))),
      selected = ifelse(input$selectInput_selectFit == "Not selected" && values$show_fit != "Not selected",
                        values$show_fit, "Not selected")
    )

    updateSelectInput(
      session, "selectInput_selectBestFit",
      choices  = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs))),
      selected = "Not selected"
    )

    # Keep the sample dropdowns in sync (choices already set elsewhere)
    # Re-apply parameter fields if we have a selected run
    if (nrow(selected_run) > 0) {
      updateTextInput(session, "textInput_newDipLogR", label = NULL, value = "")
      updateTextInput(session, "textInput_newPurityCval",  label = NULL, value = selected_run$purity_run_cval)
      updateTextInput(session, "textInput_newHisensCval",  label = NULL, value = selected_run$hisens_run_cval)
      updateTextInput(session, "textInput_newPurityMinNHet", label = NULL, value = selected_run$purity_run_nhet)
      updateTextInput(session, "textInput_newHisensMinNHet", label = NULL, value = selected_run$hisens_run_nhet)
      updateTextInput(session, "textInput_newSnpWindowSize", label = NULL, value = selected_run$purity_run_snp_nbhd)
      updateTextInput(session, "textInput_newNormalDepth",   label = NULL, value = selected_run$purity_run_ndepth)
      updateSelectInput(session, "selectInput_newFacetsLib",
                        choices  = as.list(values$config$facets_lib$version),
                        selected = selected_run$purity_run_version)
    }

    # Make sure the fit panel visibility reflects perms/mode
    output$verbatimTextOutput_runParams <- renderText({})
    output$imageOutput_pngImage1 <- renderImage({ list(src = "", width = 0, height = 0) }, deleteFile = FALSE)

    # Minimal show/hide logic untouched (same as your current observer’s intent)
    # – we’re leaving your existing show/hide observers as-is

    finalize_pane_2n("main")
    # The fit observer will not fire if the new sample sits on the same fit
    # name as the old one, so reset the run-type choices here as well.
    sync_fit_type_choices("main")

    set_default_countFile()
  }




  observeEvent(input$selectInput_selectSample_compare, {
    if (identical(Sys.getenv("FP_MODE", ""), "vm") || !skipSampleChange()) {
      handleSampleChange_compare()
    }
  })



  handleSampleChange_compare <- function(sample_path_override = NULL) {
    row <- manifest_row_for(input$selectInput_selectSample_compare, values$loaded_path_compare)
    selected_sample <- if (is.null(row)) "" else as.character(row$sample_id[1])
    selected_sample_path <- if (!is.null(sample_path_override)) {
      sample_path_override
    } else if (is.null(row)) "" else as.character(row$path[1])

    # Always (re)load runs for the compare sample
    progress <- shiny::Progress$new(); on.exit(progress$close(), add = TRUE)
    progress$set(message = "Loading FACETS runs for the selected sample:", value = 0)

    if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
      values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress, FALSE)
    } else {
      mount_df <- get_mount_info()

      hit_idx <- unlist(sapply(mount_df$local_path, function(local_path) {
        grepl(local_path, selected_sample_path)
      }))
      matched_row <- mount_df[hit_idx, , drop = FALSE]

      if (nrow(matched_row) > 0) {
        values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress, FALSE)
      } else {
        values$sample_runs_compare <- load_runs_for_pane("compare", selected_sample, selected_sample_path, progress)
      }
    }

    if (is.null(values$sample_runs_compare) || nrow(values$sample_runs_compare) == 0) return(NULL)

    # Storage switch handling (mirrors base sample logic, but non-blocking)
    personal_repo_meta_file <- file.path(fp_personal_path())
    if (!file.exists(personal_repo_meta_file)) {
      create_personal_storage_file()
      shinyWidgets::updateSwitchInput(session, "storageType_compare", value = TRUE)
    } else {
      df_personal <- read.table(
        personal_repo_meta_file,
        sep = "\t",
        header = TRUE,
        stringsAsFactors = FALSE,
        na.strings = "",
        fill = TRUE
      )
      in_personal <- selected_sample_path %in% df_personal$Personal
      shinyWidgets::updateSwitchInput(session, "storageType_compare", value = !isTRUE(in_personal == TRUE))
    }

    # Update review status table for compare set
    refresh_review_status(selected_sample, selected_sample_path, values$sample_runs_compare)

    # Choose a starting fit (best > default > Not selected)
    selected_run <- values$sample_runs_compare %>% dplyr::filter(fit_name == "default") %>% head(n = 1)
    if (nrow(values$sample_runs_compare %>% dplyr::filter(is_best_fit)) == 1) {
      selected_run <- values$sample_runs_compare %>% dplyr::filter(is_best_fit) %>% head(n = 1)
    } else {
      default_fit <- manifest_default_fit(selected_sample, selected_sample_path)
      selected_run <- values$sample_runs_compare %>% dplyr::filter(fit_name == default_fit) %>% head(n = 1)
    }

    values$show_fit_compare <- ifelse(nrow(selected_run) == 0, "Not selected", selected_run$fit_name)

    updateSelectInput(
      session, "selectInput_selectFit_compare",
      choices  = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs_compare))),
      selected = ifelse(
        input$selectInput_selectFit_compare == "Not selected" && values$show_fit_compare != "Not selected",
        values$show_fit_compare,
        "Not selected"
      )
    )

    updateSelectInput(
      session, "selectInput_selectBestFit_compare",
      choices  = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs_compare))),
      selected = "Not selected"
    )

    output$verbatimTextOutput_runParams_compare <- renderText({})
    output$imageOutput_pngImage2 <- renderImage({ list(src = "", width = 0, height = 0) }, deleteFile = FALSE)

    finalize_pane_2n("compare")
    sync_fit_type_choices("compare")
  }



  observeEvent(input$selectInput_selectFit, {

    output$verbatimTextOutput_runParams <- renderText({})
    output$imageOutput_pngImage1 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)

    if ( input$selectInput_selectFit == 'Not selected') {
      if (!is.null(values$show_fit) && values$show_fit != '') {
        updateSelectInput(session, "selectInput_selectFit",
                          choices = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs))),
                          selected = values$show_fit
        )
        values$show_fit = ''
      }
      return (NULL)
    }

    # update other text options
    selected_run <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]
    # The fit dropdown can name a fit the pane no longer holds (a failed
    # reload leaves sample_runs empty); `if (NULL)` here used to kill the session.
    if (is.null(selected_run) || nrow(selected_run) == 0) return(NULL)
    if ( selected_run$is_best_fit[1]) {
      shinyjs::showElement(id="div_bestFitTrophy", anim = TRUE, animType = "fade", time = 0.5)
    } else {
      shinyjs::hideElement(id="div_bestFitTrophy", anim = TRUE, animType = "fade", time = 0.5)
    }

    output$verbatimTextOutput_name_of_qc_fit <- renderText({
      paste0(selected_run$fit_name)
    })


    if(input$compareFitsCheck)
    {
      selected_run_compare <- values$sample_runs_compare[which(values$sample_runs_compare$fit_name == paste0(input$selectInput_selectFit_compare)),]

      output$datatable_QC_flags <- DT::renderDataTable({
        filter_columns = c("homdel_filter", "diploid_seg_filter", "waterfall_filter",
                           "hyper_seg_filter", "high_ploidy_filter", "valid_purity_filter",
                           "em_cncf_icn_discord_filter", "dipLogR_too_low_filter",
                           "icn_allelic_state_concordance_filter", "subclonal_genome_filter", "contamination_filter")
        filter_names = c("Homozygous deletions", "Diploid segments (in dipLogR)", "No Waterfall pattern",
                         "No hyper segmentation", "Not high ploidy", "Has valid purity",
                         "em vs. cncf TCN/LCN discordance", "dipLogR not too low",
                         "ICN is discordant with allelic state ", "High % subclonal","contamination check")

        df <- data.frame(filter_name = filter_names,
                         passed = unlist(selected_run[, paste0(filter_columns, '_pass')], use.names = F),
                         passed_compare = unlist(selected_run_compare[, paste0(filter_columns, '_pass')], use.names = F),
                         note = unlist(selected_run[, paste0(filter_columns, '_note')], use.names = F))
        gicon <- function(x) as.character(icon(x, lib = "glyphicon"))
        DT::datatable(df %>%
                        mutate(passed = ifelse(passed, gicon('ok'), gicon('remove')))
                         %>% mutate(passed_compare = ifelse(passed_compare, gicon('ok'), gicon('remove'))),
                      selection=list(mode='single'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets=0:2)),
                                     pageLength = 50, dom = 't', rownames= FALSE),
                      colnames = c("Filter" , pane_label_2n(selected_run, values$is_2n, values$fit_class), pane_label_2n(selected_run_compare, values$is_2n_compare, values$fit_class_compare), "Flag Description"),
                      escape=F)
      })

      combined_run <- rbind(selected_run, selected_run_compare)
      output$datatable_QC_metrics <- DT::renderDataTable({
        DT::datatable(combined_run %>%
                        select(-ends_with("note")) %>%
                        select(-ends_with("pass")) %>%
                        t,
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        pageLength = 200,
                        dom = 't',
                        rownames = FALSE
                      ),
                      colnames = c(""))
      })

    }
    else
    {
      output$datatable_QC_flags <- DT::renderDataTable({
        filter_columns = c("homdel_filter", "diploid_seg_filter", "waterfall_filter",
                           "hyper_seg_filter", "high_ploidy_filter", "valid_purity_filter",
                           "em_cncf_icn_discord_filter", "dipLogR_too_low_filter",
                           "icn_allelic_state_concordance_filter", "subclonal_genome_filter", "contamination_filter")
        filter_names = c("Homozygous deletions", "Diploid segments (in dipLogR)", "No Waterfall pattern",
                         "No hyper segmentation", "Not high ploidy", "Has valid purity",
                         "em vs. cncf TCN/LCN discordance", "dipLogR not too low",
                         "ICN is discordant with allelic state ", "High % subclonal","contamination check")

        df <- data.frame(filter_name = filter_names,
                         passed = unlist(selected_run[, paste0(filter_columns, '_pass')], use.names = F),
                         note = unlist(selected_run[, paste0(filter_columns, '_note')], use.names = F))
        gicon <- function(x) as.character(icon(x, lib = "glyphicon"))
        DT::datatable(df %>%
                        mutate(passed = ifelse(passed, gicon('ok'), gicon('remove'))),
                      selection=list(mode='single'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets=0:2)),
                                     pageLength = 50, dom = 't', rownames= FALSE),
                      colnames = c("Filter" , selected_run$tumor_sample_id, "Note"),
                      escape=F)
      })

      output$datatable_QC_metrics <- DT::renderDataTable({
        DT::datatable(selected_run %>%
                        select(-ends_with("note")) %>%
                        select(-ends_with("pass")) %>%
                        t,
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        pageLength = 200,
                        dom = 't',
                        rownames = FALSE
                      ),
                      colnames = c(""))
      })
    }

    ## if 'purity' run exists, show it by default; otherwise show the hisens run.
    ## The following piece of code is just a hack to fool the reactive environment to trigger showing
    ## selected run on the first selection
    values$show_fit_type = ifelse(!is.na(selected_run$purity_run_version[1]), 'Purity', 'Hisens')

    # 2n only: offer Ultra when this fit has an ultra sibling and the user is
    # fully authorized. Passing `choices` here (rather than in a separate update)
    # keeps the single round-trip the hack above depends on; the flip below still
    # lands on Purity/Hisens, both of which are always present, so the snap-back
    # in the fitType observer fires exactly as it does for a standard sample.
    # Standard samples get the base pair back (clearing any Ultra left by a
    # previous 2n sample); push_fit_type_choices only re-renders on change.
    push_fit_type_choices(
      "main",
      fit_type_choices_2n(values$is_2n, authorized_full(),
                          values$sample_runs, input$selectInput_selectFit),
      if (is.null(input$radioGroupButton_fitType) ||
          input$radioGroupButton_fitType == 'Hisens') "Purity" else "Hisens")
  })


  observeEvent(input$selectInput_selectFit_compare, {

    output$verbatimTextOutput_runParams_compare <- renderText({})
    output$imageOutput_pngImage2 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)

    if ( input$selectInput_selectFit_compare == 'Not selected') {
      if (!is.null(values$show_fit_compare) && values$show_fit_compare != '') {
        updateSelectInput(session, "selectInput_selectFit_compare",
                          choices = as.list(c("Not selected", fit_choices_for_pane(values$sample_runs_compare))),
                          selected = values$show_fit_compare
        )
        values$show_fit_compare = ''
      }
      return (NULL)
    }

    # update other text options
    selected_run <- values$sample_runs_compare[which(values$sample_runs_compare$fit_name == paste0(input$selectInput_selectFit_compare)),]
    if (is.null(selected_run) || nrow(selected_run) == 0) return(NULL)
    if ( selected_run$is_best_fit[1]) {
      shinyjs::showElement(id="div_bestFitTrophy_compare", anim = TRUE, animType = "fade", time = 0.5)
    } else {
      shinyjs::hideElement(id="div_bestFitTrophy_compare", anim = TRUE, animType = "fade", time = 0.5)
    }


    if(input$compareFitsCheck)
    {
      selected_run_base <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]

      output$datatable_QC_flags <- DT::renderDataTable({
        filter_columns = c("homdel_filter", "diploid_seg_filter", "waterfall_filter",
                           "hyper_seg_filter", "high_ploidy_filter", "valid_purity_filter",
                           "em_cncf_icn_discord_filter", "dipLogR_too_low_filter",
                           "icn_allelic_state_concordance_filter", "subclonal_genome_filter", "contamination_filter")
        filter_names = c("Homozygous deletions", "Diploid segments (in dipLogR)", "No Waterfall pattern",
                         "No hyper segmentation", "Not high ploidy", "Has valid purity",
                         "em vs. cncf TCN/LCN discordance", "dipLogR not too low",
                         "ICN is discordant with allelic state ", "High % subclonal","contamination check")

        df <- data.frame(filter_name = filter_names,
                         passed = unlist(selected_run_base[, paste0(filter_columns, '_pass')], use.names = F),
                         passed_compare = unlist(selected_run[, paste0(filter_columns, '_pass')], use.names = F),
                         note = unlist(selected_run[, paste0(filter_columns, '_note')], use.names = F))
        gicon <- function(x) as.character(icon(x, lib = "glyphicon"))
        DT::datatable(df %>%
                        mutate(passed = ifelse(passed, gicon('ok'), gicon('remove')))
                      %>% mutate(passed_compare = ifelse(passed_compare, gicon('ok'), gicon('remove'))),
                      selection=list(mode='single'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets=0:2)),
                                     pageLength = 50, dom = 't', rownames= FALSE),
                      colnames = c("Filter" , pane_label_2n(selected_run_base, values$is_2n, values$fit_class), pane_label_2n(selected_run, values$is_2n_compare, values$fit_class_compare), "Flag Description"),
                      escape=F)
      })

      combined_run <- rbind(selected_run_base, selected_run)
      output$datatable_QC_metrics <- DT::renderDataTable({
        DT::datatable(combined_run %>%
                        select(-ends_with("note")) %>%
                        select(-ends_with("pass")) %>%
                        t,
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        pageLength = 200,
                        dom = 't',
                        rownames = FALSE
                      ),
                      colnames = c(""))
      })
    }


    ## if 'purity' run exists, show it by default; otherwise show the hisens run.
    ## The following piece of code is just a hack to fool the reactive environment to trigger showing
    ## selected run on the first selection
    values$show_fit_type_compare = ifelse(!is.na(selected_run$purity_run_version[1]), 'Purity', 'Hisens')

    # 2n only: same Ultra treatment as the main pane (see above).
    push_fit_type_choices(
      "compare",
      fit_type_choices_2n(values$is_2n_compare, authorized_full(),
                          values$sample_runs_compare, input$selectInput_selectFit_compare),
      if (is.null(input$radioGroupButton_fitType_compare) ||
          input$radioGroupButton_fitType_compare == 'Hisens') "Purity" else "Hisens")
  })


  observeEvent(input$dynamic_dipLogR, {
    if (input$dynamic_dipLogR) {
      session$sendCustomMessage("toggleOverlay", TRUE)
    } else {
      session$sendCustomMessage("toggleOverlay", FALSE)
    }
  })


  observeEvent(input$textInput_newDipLogR, {
    shinyWidgets::updateMaterialSwitch(session, "dynamic_dipLogR", value = FALSE)
  })


  # Initialize the default columns for Arm-Level
  observeEvent(processed_armLevel_data(), {
    data <- processed_armLevel_data()

    if (is.null(data)) return()

    # Set the armLevel_columns if not already set
    if (is.null(armLevel_columns())) {
      armLevel_columns(names(data))

      # Create armLevel_columns_compare with prefixed names
      compare_columns <- c(
        paste0("sample1_", names(data)),
        paste0("sample2_", names(data))
      )
      armLevel_columns_compare(compare_columns)

      # Set initial selected columns based on defaults
      initial_selected <- intersect(default_armLevel_columns, names(data))
      updateCheckboxGroupInput(session, "selectedColumns_sample1_armLevel",
                               choices = names(data),
                               selected = initial_selected)
    }
  })

  observeEvent(input$displayMode_armLevel, {
    current_columns <- c(input$selectedColumns_sample1_armLevel, input$selectedColumns_sample2_armLevel)
    available_columns <- armLevel_columns()
    available_columns_compare <- armLevel_columns_compare()

    if (input$displayMode_armLevel) {
      # Switching to long form (displayMode_armLevel = TRUE)

      # Convert selected short form columns back to long form
      selected_long <- unique(gsub("^sample1_|^sample2_", "", current_columns))

      updateCheckboxGroupInput(session, "selectedColumns_sample1_armLevel",
                               choices = available_columns,
                               selected = intersect(selected_long, available_columns))

      # Clear sample2 columns
      updateCheckboxGroupInput(session, "selectedColumns_sample2_armLevel",
                               choices = character(0),
                               selected = character(0))

    } else {
      # Switching to short form (displayMode_armLevel = FALSE)

      # Convert selected long form columns to short form
      selected_short_sample1 <- paste0("sample1_", intersect(current_columns, available_columns))
      selected_short_sample2 <- paste0("sample2_", intersect(current_columns, available_columns))

      sample1_choices <- intersect(available_columns_compare, paste0("sample1_", available_columns))
      sample2_choices <- intersect(available_columns_compare, paste0("sample2_", available_columns))

      updateCheckboxGroupInput(session, "selectedColumns_sample1_armLevel",
                               choices = sample1_choices,
                               selected = intersect(c(selected_short_sample1, input$selectedColumns_sample1_armLevel), sample1_choices))

      updateCheckboxGroupInput(session, "selectedColumns_sample2_armLevel",
                               choices = sample2_choices,
                               selected = intersect(c(selected_short_sample2, input$selectedColumns_sample2_armLevel), sample2_choices))
    }
  })

  # Explains an intentionally empty gene/arm table (e.g. an ultra run, which
  # carries no per-fit annotation files). Empty string renders as nothing.
  output$geneLevel_note <- renderText({ values$geneLevel_note %||% "" })
  output$armLevel_note  <- renderText({ values$armLevel_note  %||% "" })

  processed_armLevel_data <- reactive({
    # Resolve per pane: 'Ultra' views the nested <fit>/ultra run, which produces
    # no arm-level file -- the note below explains the empty table instead of
    # leaving the tab silently blank. Standard panes are unaffected.
    view1 <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                 input$radioGroupButton_fitType)
    view2 <- resolve_view_run_2n(values$sample_runs_compare, input$selectInput_selectFit_compare,
                                 input$radioGroupButton_fitType_compare)
    selected_run          <- view1$run
    selected_run_compare  <- view2$run

    req(input$radioGroupButton_fitType, selected_run)

    values$armLevel_note <- ""

    armLevel_data1 <- tryCatch({
      if (isTRUE(values$is_2n)) get_armLevel_table_2n(view1$type, selected_run)
      else                      get_armLevel_table(view1$type, selected_run)
    }, error = function(e) {
      return(NULL)
    })

    if (is.null(armLevel_data1) || nrow(armLevel_data1) == 0) {
      if (isTRUE(view1$is_ultra)) {
        values$armLevel_note <- "Arm-level calls are not produced for ultra runs."
      }
      return(NULL)
    }

    if (!input$compareFitsCheck) {
      return(armLevel_data1)
    }

    armLevel_data2 <- if (!is.null(input$radioGroupButton_fitType_compare) && !is.null(selected_run_compare)) {
      tryCatch({
        if (isTRUE(values$is_2n_compare)) get_armLevel_table_2n(view2$type, selected_run_compare)
        else                              get_armLevel_table(view2$type, selected_run_compare)
      }, error = function(e) {
        NULL
      })
    } else {
      NULL
    }

    combined_armLevel_data <- if (is.null(armLevel_data2) || nrow(armLevel_data2) == 0) {
      armLevel_data1
    } else {
      if (input$displayMode_armLevel) {
        rbind(armLevel_data1, armLevel_data2)
      } else {
        common_columns <- intersect(names(armLevel_data1), names(armLevel_data2))
        for (col in common_columns) {
          armLevel_data1[[col]] <- as.character(armLevel_data1[[col]])
          armLevel_data2[[col]] <- as.character(armLevel_data2[[col]])
        }
        armLevel_data1 <- armLevel_data1 %>% dplyr::rename_with(~ paste0("sample1_", .))
        armLevel_data2 <- armLevel_data2 %>% dplyr::rename_with(~ paste0("sample2_", .))
        combined <- dplyr::full_join(armLevel_data1, armLevel_data2, by = c("sample1_arm" = "sample2_arm"))
        combined[is.na(combined)] <- "-"
        combined
      }
    }

    return(combined_armLevel_data)
  })


  observeEvent(processed_geneLevel_data(), {
    data <- processed_geneLevel_data()

    # Set the geneLevel_columns if not already set
    if (is.null(geneLevel_columns())) {
      geneLevel_columns(names(data))

      # Create geneLevel_columns_compare with prefixed names
      compare_columns <- c(
        paste0("sample1_", names(data)),
        paste0("sample2_", names(data))
      )
      geneLevel_columns_compare(compare_columns)

      # Set initial selected columns based on defaults
      initial_selected <- intersect(default_geneLevel_columns, names(data))
      updateCheckboxGroupInput(session, "selectedColumns_sample1",
                               choices = names(data),
                               selected = initial_selected)
    }
  })

  observeEvent(input$displayMode_geneLevel, {
    current_columns <- c(input$selectedColumns_sample1, input$selectedColumns_sample2)
    available_columns <- geneLevel_columns()
    available_columns_compare <- geneLevel_columns_compare()

    if (input$displayMode_geneLevel) {
      # Switching to long form (displayMode_geneLevel = TRUE)
      selected_long <- unique(gsub("^sample1_|^sample2_", "", current_columns))

      updateCheckboxGroupInput(session, "selectedColumns_sample1",
                               choices = available_columns,
                               selected = intersect(selected_long, available_columns))

      # Clear sample2 columns
      updateCheckboxGroupInput(session, "selectedColumns_sample2",
                               choices = character(0),
                               selected = character(0))

    } else {
      # Switching to short form (displayMode_geneLevel = FALSE)
      selected_short_sample1 <- paste0("sample1_", intersect(current_columns, available_columns))
      selected_short_sample2 <- paste0("sample2_", intersect(current_columns, available_columns))

      sample1_choices <- intersect(available_columns_compare, paste0("sample1_", available_columns))
      sample2_choices <- intersect(available_columns_compare, paste0("sample2_", available_columns))

      updateCheckboxGroupInput(session, "selectedColumns_sample1",
                               choices = sample1_choices,
                               selected = intersect(c(selected_short_sample1, input$selectedColumns_sample1), sample1_choices))

      updateCheckboxGroupInput(session, "selectedColumns_sample2",
                               choices = sample2_choices,
                               selected = intersect(c(selected_short_sample2, input$selectedColumns_sample2), sample2_choices))
    }
  })

  processed_geneLevel_data <- reactive({
    # See processed_armLevel_data: 'Ultra' has no gene-level file either.
    view1 <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                 input$radioGroupButton_fitType)
    view2 <- resolve_view_run_2n(values$sample_runs_compare, input$selectInput_selectFit_compare,
                                 input$radioGroupButton_fitType_compare)
    selected_run          <- view1$run
    selected_run_compare  <- view2$run

    req(input$radioGroupButton_fitType, selected_run)

    values$geneLevel_note <- ""

    geneLevel_data1 <- tryCatch({
      if (isTRUE(values$is_2n)) get_geneLevel_table_2n(view1$type, selected_run)
      else                      get_geneLevel_table(view1$type, selected_run)
    }, error = function(e) {
      return(NULL)
    })

    if (is.null(geneLevel_data1) || nrow(geneLevel_data1) == 0) {
      if (isTRUE(view1$is_ultra)) {
        values$geneLevel_note <- "Gene-level calls are not produced for ultra runs."
      }
      return(NULL)
    }

    if (!input$compareFitsCheck) {
      return(geneLevel_data1)
    }

    geneLevel_data2 <- if (!is.null(input$radioGroupButton_fitType_compare) && !is.null(selected_run_compare)) {
      tryCatch({
        if (isTRUE(values$is_2n_compare)) get_geneLevel_table_2n(view2$type, selected_run_compare)
        else                              get_geneLevel_table(view2$type, selected_run_compare)
      }, error = function(e) {
        NULL
      })
    } else {
      NULL
    }

    combined_geneLevel_data <- if (is.null(geneLevel_data2) || nrow(geneLevel_data2) == 0) {
      geneLevel_data1
    } else {
      if (input$displayMode_geneLevel) {
        rbind(geneLevel_data1, geneLevel_data2)
      } else {
        common_columns <- intersect(names(geneLevel_data1), names(geneLevel_data2))
        for (col in common_columns) {
          geneLevel_data1[[col]] <- as.character(geneLevel_data1[[col]])
          geneLevel_data2[[col]] <- as.character(geneLevel_data2[[col]])
        }
        geneLevel_data1 <- geneLevel_data1 %>% dplyr::rename_with(~ paste0("sample1_", .))
        geneLevel_data2 <- geneLevel_data2 %>% dplyr::rename_with(~ paste0("sample2_", .))
        combined <- dplyr::full_join(geneLevel_data1, geneLevel_data2, by = c("sample1_gene" = "sample2_gene"))
        combined[is.na(combined)] <- "-"
        combined
      }
    }

    return(combined_geneLevel_data)
  })


  observeEvent(input$displayOptionsSwitch_geneLevel, {
    if (input$displayOptionsSwitch_geneLevel) {
      # When display options are turned on, show the selected columns div
      shinyjs::show("selectColumnsDiv_geneLevel", anim = TRUE, animType = "slide")

      # Only show displayModeSwitchDiv_geneLevel if compareFitsSwitch is on
      if (input$compareFitsCheck) {
        shinyjs::show("displayModeSwitchDiv_geneLevel", anim = TRUE, animType = "slide")
      }
    } else {
      # When display options are turned off, hide both divs
      shinyjs::hide("selectColumnsDiv_geneLevel", anim = TRUE, animType = "slide")
      shinyjs::hide("displayModeSwitchDiv_geneLevel", anim = TRUE, animType = "slide")
    }
  })

  observeEvent(input$displayOptionsSwitch_armLevel, {
    if (input$displayOptionsSwitch_armLevel) {
      # When display options are turned on, show the selected columns div
      shinyjs::show("selectColumnsDiv_armLevel", anim = TRUE, animType = "slide")

      # Only show displayModeSwitchDiv_armLevel if compareFitsSwitch is on
      if (input$compareFitsCheck) {
        shinyjs::show("displayModeSwitchDiv_armLevel", anim = TRUE, animType = "slide")
      }
    } else {
      # When display options are turned off, hide both divs
      shinyjs::hide("selectColumnsDiv_armLevel", anim = TRUE, animType = "slide")
      shinyjs::hide("displayModeSwitchDiv_armLevel", anim = TRUE, animType = "slide")
    }
  })


  observeEvent(input$compareFitsCheck, {
    # Resolve per pane so an 'Ultra' view renders the nested ultra run; identity
    # for Purity/Hisens, i.e. unchanged for standard samples.
    view1 <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                 input$radioGroupButton_fitType)
    view2 <- resolve_view_run_2n(values$sample_runs_compare, input$selectInput_selectFit_compare,
                                 input$radioGroupButton_fitType_compare)
    selected_run          <- view1$run
    selected_run_compare  <- view2$run
    view_fit_type         <- view1$type
    view_fit_type_compare <- view2$type


    if (input$compareFitsCheck) {
      output$datatable_QC_flags <- DT::renderDataTable({
        filter_columns = c("homdel_filter", "diploid_seg_filter", "waterfall_filter",
                           "hyper_seg_filter", "high_ploidy_filter", "valid_purity_filter",
                           "em_cncf_icn_discord_filter", "dipLogR_too_low_filter",
                           "icn_allelic_state_concordance_filter", "subclonal_genome_filter", "contamination_filter")
        filter_names = c("Homozygous deletions", "Diploid segments (in dipLogR)", "No Waterfall pattern",
                         "No hyper segmentation", "Not high ploidy", "Has valid purity",
                         "em vs. cncf TCN/LCN discordance", "dipLogR not too low",
                         "ICN is discordant with allelic state ", "High % subclonal","contamination check")

        df <- data.frame(filter_name = filter_names,
                         passed = unlist(selected_run[, paste0(filter_columns, '_pass')], use.names = F),
                         passed_compare = unlist(selected_run_compare[, paste0(filter_columns, '_pass')], use.names = F),
                         note = unlist(selected_run[, paste0(filter_columns, '_note')], use.names = F))
        gicon <- function(x) as.character(icon(x, lib = "glyphicon"))
        DT::datatable(df %>%
                        mutate(passed = ifelse(passed, gicon('ok'), gicon('remove')))
                      %>% mutate(passed_compare = ifelse(passed_compare, gicon('ok'), gicon('remove'))),
                      selection=list(mode='single'),
                      options = list(columnDefs = list(list(className = 'dt-center', targets=0:2)),
                                     pageLength = 50, dom = 't', rownames= FALSE),
                      colnames = c("Filter" , pane_label_2n(selected_run, values$is_2n, values$fit_class), pane_label_2n(selected_run_compare, values$is_2n_compare, values$fit_class_compare), "Flag Description"),
                      escape=F)
      })

      output$datatable_cncf <- DT::renderDataTable({
        cncf_data1 <- cncf_table_or_notify(view_fit_type, selected_run)
        cncf_data2 <- cncf_table_or_notify(view_fit_type_compare, selected_run_compare)

        # cncf_table_or_notify() already explained the failure in its own modal.
        if (is.null(cncf_data1) || is.null(cncf_data2)) { return(NULL) }
        if (dim(cncf_data1)[1] == 0 || dim(cncf_data2)[1] == 0) {
          showModal(modalDialog(title = "CNCF file missing", "Invalid CNCF file"))
          return()
        }

        combined_data <- rbind(cncf_data1, cncf_data2)

        DT::datatable(combined_data,
                      selection = list(mode = 'single'),
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        search = keep_dt_search("datatable_cncf"),
                        pageLength = 50,
                        rownames = FALSE
                      ))
      })



      output$datatable_geneLevel <- DT::renderDataTable({
        data <- processed_geneLevel_data()

        if (is.null(data)) return(NULL)

        # Subset the data based on selected columns, but only select columns that exist in the data
        selected_cols <- intersect(c(input$selectedColumns_sample1, input$selectedColumns_sample2), names(data))
        if (!is.null(selected_cols) && length(selected_cols) > 0) {
          data <- data[, selected_cols, drop = FALSE]
        }

        DT::datatable(data,
                      selection = list(mode = 'single'),
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        search = keep_dt_search("datatable_geneLevel"),
                        pageLength = 50,
                        rownames = FALSE
                      ))
      })


      output$datatable_armLevel <- DT::renderDataTable({
        data <- processed_armLevel_data()

        if (is.null(data)) return(NULL)

        # Subset the data based on selected columns
        selected_cols <- intersect(c(input$selectedColumns_sample1_armLevel, input$selectedColumns_sample2_armLevel), names(data))
        if (!is.null(selected_cols) && length(selected_cols) > 0) {
          data <- data[, selected_cols, drop = FALSE]
        }

        DT::datatable(data,
                      selection = list(mode = 'single'),
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        search = keep_dt_search("datatable_armLevel"),
                        pageLength = 50,
                        rownames = FALSE
                      ))
      })

      combined_run <- rbind(selected_run, selected_run_compare)
      output$datatable_QC_metrics <- DT::renderDataTable({
        DT::datatable(combined_run %>%
                        select(-ends_with("note")) %>%
                        select(-ends_with("pass")) %>%
                        t,
                      options = list(
                        columnDefs = list(
                          list(targets = "_all", className = 'dt-center')
                        ),
                        pageLength = 200,
                        dom = 't',
                        rownames = FALSE
                      ),
                      colnames = c(""))
      })

      output$editableSegmentsTable <- rhandsontable::renderRHandsontable({
        cncf_data1 <- cncf_table_or_notify(view_fit_type_compare, selected_run_compare) %>%
          data.frame()
        cncf_data2 <- cncf_table_or_notify(view_fit_type, selected_run) %>%
          data.frame()

        # cncf_table_or_notify() already explained the failure in its own modal.
        if (is.null(cncf_data1) || is.null(cncf_data2)) { return(NULL) }
        if (dim(cncf_data1)[1] == 0 || dim(cncf_data2)[1] == 0) {
          showModal(modalDialog(title = "CNCF file missing", "Invalid CNCF file"))
          return()
        }

        combined_cncf_data <- rbind(cncf_data1, cncf_data2)

        if (!is.null(combined_cncf_data)) {
          rhandsontable::rhandsontable(combined_cncf_data, useTypes = FALSE, stretchH = "all") %>%
            rhandsontable::hot_table(columnSorting = TRUE,
                                     highlightRow = TRUE,
                                     highlightCol = TRUE)
        }
      })

      observe({
        if(!is.null(input$editableSegmentsTable$changes$changes)){
          shinyjs::show("button_saveChanges")
        }
      })

      updateCloseups()

    } else {

        output$datatable_QC_flags <- DT::renderDataTable({
          filter_columns = c("homdel_filter", "diploid_seg_filter", "waterfall_filter",
                             "hyper_seg_filter", "high_ploidy_filter", "valid_purity_filter",
                             "em_cncf_icn_discord_filter", "dipLogR_too_low_filter",
                             "icn_allelic_state_concordance_filter", "subclonal_genome_filter", "contamination_filter")
          filter_names = c("Homozygous deletions", "Diploid segments (in dipLogR)", "No Waterfall pattern",
                           "No hyper segmentation", "Not high ploidy", "Has valid purity",
                           "em vs. cncf TCN/LCN discordance", "dipLogR not too low",
                           "ICN is discordant with allelic state ", "High % subclonal","contamination check")

          df <- data.frame(filter_name = filter_names,
                           passed = unlist(selected_run[, paste0(filter_columns, '_pass')], use.names = F),
                           note = unlist(selected_run[, paste0(filter_columns, '_note')], use.names = F))
          gicon <- function(x) as.character(icon(x, lib = "glyphicon"))
          DT::datatable(df %>%
                          mutate(passed = ifelse(passed, gicon('ok'), gicon('remove'))),
                        selection=list(mode='single'),
                        options = list(columnDefs = list(list(className = 'dt-center', targets=0:2)),
                                       pageLength = 50, dom = 't', rownames= FALSE),
                        colnames = c("Filter" , selected_run$tumor_sample_id, "Note"),
                        escape=F)
        })

        output$datatable_cncf <- DT::renderDataTable({
          cncf_data <-
            cncf_table_or_notify(view_fit_type, selected_run)
          # cncf_table_or_notify() already explained the failure in its own modal.
          if (is.null(cncf_data)) { return(NULL) }
          if ( dim(cncf_data)[1] == 0 ){
            showModal(modalDialog( title = "CNCF file missing", "Invalid CNCF file" ))
            return()
          }
          DT::datatable(cncf_data,
                        selection=list(mode='single'),
                        options = list(
                          columnDefs = list(
                            list(targets = "_all", className = 'dt-center')
                          ),
                          search = keep_dt_search("datatable_cncf"),
                          pageLength = 50,
                          rownames = FALSE
                        ))
        })

        output$datatable_armLevel <- DT::renderDataTable({
          data <- processed_armLevel_data()

          if (is.null(data)) return(NULL)

          # Subset the data based on selected columns
          selected_cols <- intersect(c(input$selectedColumns_sample1_armLevel, input$selectedColumns_sample2_armLevel), names(data))
          if (!is.null(selected_cols) && length(selected_cols) > 0) {
            data <- data[, selected_cols, drop = FALSE]
          }

          DT::datatable(data,
                        selection = list(mode = 'single'),
                        options = list(
                          columnDefs = list(
                            list(targets = "_all", className = 'dt-center')
                          ),
                          search = keep_dt_search("datatable_armLevel"),
                          pageLength = 50,
                          rownames = FALSE
                        ))
        })


        output$datatable_geneLevel <- DT::renderDataTable({
          data <- processed_geneLevel_data()

          if (is.null(data)) return(NULL)

          # Subset the data based on selected columns, but only select columns that exist in the data
          selected_cols <- intersect(c(input$selectedColumns_sample1, input$selectedColumns_sample2), names(data))
          if (!is.null(selected_cols) && length(selected_cols) > 0) {
            data <- data[, selected_cols, drop = FALSE]
          }

          DT::datatable(data,
                        selection = list(mode = 'single'),
                        options = list(
                          columnDefs = list(
                            list(targets = "_all", className = 'dt-center')
                          ),
                          search = keep_dt_search("datatable_geneLevel"),
                          pageLength = 50,
                          rownames = FALSE
                        ))
        })



        output$editableSegmentsTable <- rhandsontable::renderRHandsontable({
          cncf_data <-
            cncf_table_or_notify(view_fit_type, selected_run) %>%
            data.frame()
          # cncf_table_or_notify() already explained the failure in its own modal.
          if (is.null(cncf_data)) { return(NULL) }
          if ( dim(cncf_data)[1] == 0 ){
            showModal(modalDialog( title = "CNCF file missing", "Invalid CNCF file" ))
            return()
          }
          if (!is.null(cncf_data)) {
            rhandsontable::rhandsontable(cncf_data,
                                         useTypes=FALSE, stretchH = "all") %>%
              rhandsontable::hot_table(columnSorting = TRUE,
                                       highlightRow = TRUE,
                                       highlightCol = TRUE)
          }
        })

        observe({
          if(!is.null(input$editableSegmentsTable$changes$changes)){
            shinyjs::show("button_saveChanges")
          }
        })

        output$datatable_QC_metrics <- DT::renderDataTable({
          DT::datatable(selected_run %>%
                          select(-ends_with("note")) %>%
                          select(-ends_with("pass")) %>%
                          t,
                        options = list(
                          columnDefs = list(
                            list(targets = "_all", className = 'dt-center')
                          ),
                          pageLength = 200,
                          dom = 't',
                          rownames = FALSE
                        ),
                        colnames = c(""))
        })

        updateCloseups()

    }
  })


  observeEvent(input$compareFitsCheck, {
    data <- processed_geneLevel_data()
    if (is.null(data)) return()

    if (input$compareFitsCheck) {
      # Show the elements when compareFitsCheck is true
      shinyjs::showElement(id = "selectBox_compare", anim = TRUE, animType = "slide")
      shinyjs::showElement(id = "runType_compare", anim = TRUE, animType = "slide")
      shinyjs::show("div_imageOutput_pngImage2", anim = TRUE, animType = "fade", time = 1)
      shinyjs::runjs("$('#displayModeSwitchDiv_geneLevel').removeClass('hidden');")
      shinyjs::runjs("$('#displayModeSwitchDiv_armLevel').removeClass('hidden');")

      shinyWidgets::updateSwitchInput(session, "displayMode_geneLevel", value = input$displayMode_geneLevel)
      shinyWidgets::updateSwitchInput(session, "displayMode_armLevel", value = input$displayMode_armLevel)

      if (input$displayOptionsSwitch_geneLevel) {
        shinyjs::show("displayModeSwitchDiv_geneLevel", anim = TRUE, animType = "slide")
      }
      if (input$displayOptionsSwitch_armLevel) {
        shinyjs::show("displayModeSwitchDiv_armLevel", anim = TRUE, animType = "slide")
      }
    } else {
      # Hide the elements when compareFitsCheck is false
      shinyjs::hideElement(id = "selectBox_compare", anim = TRUE, animType = "slide")
      shinyjs::hideElement(id = "runType_compare", anim = TRUE, animType = "slide")
      shinyjs::hide("div_imageOutput_pngImage2", anim = TRUE, animType = "fade", time = 1)
      shinyjs::hide("displayModeSwitchDiv_geneLevel", anim = TRUE, animType = "slide")
      shinyjs::hide("displayModeSwitchDiv_armLevel", anim = TRUE, animType = "slide")
      shinyjs::runjs("$('#displayModeSwitchDiv_geneLevel').addClass('hidden');")
      shinyjs::runjs("$('#displayModeSwitchDiv_armLevel').addClass('hidden');")

      shinyWidgets::updateSwitchInput(session, "displayMode_geneLevel", value = TRUE)
      shinyWidgets::updateSwitchInput(session, "displayMode_armLevel", value = TRUE)
    }
  })


#  observeEvent(input$use_remote_refit_switch, {
#    if (is_vm_mode()) {
#      shinyjs::show("remote_refit_options", anim = TRUE, animType = "slide")
#      return()
#    }

#    if (input$use_remote_refit_switch) {
#      shinyjs::show("remote_refit_options", anim = TRUE, animType = "slide")
#    } else {
#      shinyjs::hide("remote_refit_options", anim = TRUE, animType = "slide")
#    }
#  })


  observeEvent(input$button_addReview, {
    if (read_only_block("Reviews")) return()

    if (!((session_data$password_personal == 1 && !input$storageType) || session_data$password_valid == 1)) {
      showNotification("You are not authorized to review this sample.", type = "error", duration = 5)
      return()
    }

    #selected_run <- values$sample_runs[1,]
    selected_run <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]
    sample = selected_run$tumor_sample_id[1]
    path = selected_run$path[1]

    if (!verify_access_to_write(path)) {
      showModal(modalDialog(
        title = "Failed to add review",
        paste0("You do not have permissions to create/edit: ", path, "/facets_review.manifest")
      ))
      return(NULL)
    }

    facets_qc = as.character(selected_run$facets_qc[1])
    facets_qc_version = as.character(selected_run$facets_qc_version[1])
    facets_suite_version = as.character(selected_run$facets_suite_version[1])

    review_status = input$radioButtons_reviewStatus
    fit_name = input$selectInput_selectBestFit[1]

    # Rule 15: ultra runs are view-only. They are filtered out of the best-fit
    # dropdown, so this is a belt-and-braces guard against a stale value.
    if (isTRUE(is_ultra_fit_2n(fit_name))) {
      showNotification("Ultra runs are view-only and cannot be selected as a fit.",
                       type = "error", duration = 5)
      return(NULL)
    }

    fp_user <- Sys.getenv("FP_USER_ID", "")
    is_vm <- nzchar(fp_user)

    signed_as <- if (is_vm) fp_user else {
      x <- tryCatch(system("whoami", intern = TRUE), error = function(e) character(0))
      x <- x[nzchar(x)]
      if (length(x) > 0) x[[1]] else ""
    }

    if (!nzchar(signed_as)) {
      showNotification("Unable to determine signed_as (FP_USER_ID missing and whoami failed).", type = "error")
      return(NULL)
    }



    note = input$textAreaInput_reviewNote[1]
    use_only_purity_run = input$checkbox_purity_only[1]
    use_edited_cncf = input$checkbox_use_edited_cncf[1]
    reviewer_set_purity = input$textInput_purity[1]

    ### reset review stauts fields
    #updateSelectInput(session, 'selectInput_selectBestFit', choices=c("Not selected"))
    updateCheckboxInput(session, 'checkbox_purity_only', value = F)
    updateCheckboxInput(session, 'checkbox_use_edited_cncf', value = F)
    updateRadioButtons(session, 'radioButtons_reviewStatus', selected='not_reviewed')
    updateTextInput(session, 'textInput_purity', value='')
    updateTextAreaInput(session, 'textAreaInput_reviewNote', value='')

    ### make sure the edited cncf file exists
    if (use_edited_cncf) {
      cncf_filename = paste0(path, fit_name, '/', sample, '_',
                             ifelse(use_only_purity_run, 'purity', 'hisens'),
                             '.cncf.edited.txt')
      if (!file.exists(cncf_filename)) {
        showModal(modalDialog(
          title = "Failed", paste0("Review not added. CNCF file assigned to this review does not exist. ",
                                             cncf_filename)
        ))
        return(NULL)
      }
    }

    df <- get_review_status(sample, path)

    if (nrow(df) > 0){
      ## check if the sample has been recently reviewed (in the past 1hr)
      cur_time = Sys.time()
      if (any(which(as.numeric(difftime(cur_time, df$date_reviewed, units="hours")) < 1))) {
        showModal(modalDialog(
          title = "ALERT", paste0("This sample has been reviewed within the past hour.
                                  Your review is added but make sure all is tight.")
        ))
      }
    }

    df <- data.frame(
      sample = c(sample),
      path = c(path),
      review_status = c(review_status),
      fit_name = c(fit_name),
      review_notes = c(note),
      reviewed_by = c(signed_as),
      date_reviewed = as.character(Sys.time()),
      facets_qc = c(facets_qc),
      use_only_purity_run = c(use_only_purity_run),
      use_edited_cncf = c(use_edited_cncf),
      reviewer_set_purity = c(reviewer_set_purity),
      facets_qc_version = c(facets_qc_version),
      facets_suite_version = c(facets_suite_version),
      stringsAsFactors=FALSE
    )
    if (isTRUE(values$is_2n)) {
      # 2n ruleset: in-place demotion of a superseded human best fit (rules
      # 10/14), reviewed_no_fit forced to 'Not selected' (spec sec.2), and an
      # atomic full-table write (rule 21). Rule-13 is_best_fit via the _2n
      # variant. The standard path below is untouched.
      if (!submit_review_2n(path, df)) {
        showModal(modalDialog(
          title = "Failed to add review",
          paste0("Could not write ", path, "/facets_review.manifest")
        ))
        return(NULL)
      }
      update_best_fit_status_2n(sample, path)
    } else {
      update_review_status_file(path, df)

      update_best_fit_status(sample, path)
    }

    refresh_review_status(sample, path, values$sample_runs)
  })

  observeEvent(input$radioGroupButton_fitType, {

    if (input$selectInput_selectFit == "Not selected") {
      return(NULL)
    }

    if (values$show_fit_type != "" & input$radioGroupButton_fitType != values$show_fit_type) {
      shinyWidgets::updateRadioGroupButtons(session, "radioGroupButton_fitType", selected=values$show_fit_type)
      return(NULL)
    }
    values$show_fit_type = ""

    # Defensive: a stale 'Ultra' selection can only exist on an authorized 2n
    # pane. Unreachable for a standard sample (Ultra is never in its choices).
    if (identical(input$radioGroupButton_fitType, 'Ultra') &&
        !(isTRUE(values$is_2n) && authorized_full())) {
      shinyWidgets::updateRadioGroupButtons(session, "radioGroupButton_fitType", selected = "Hisens")
      return(NULL)
    }

    output$verbatimTextOutput_runParams <- renderText({})
    output$imageOutput_pngImage1 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)

    # For every run type but 'Ultra' this is the fit's own row and the run type
    # unchanged -- i.e. exactly what this observer used to compute inline. For
    # 'Ultra' it swaps in the nested <fit>/ultra row, which is hisens-only.
    view <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                input$radioGroupButton_fitType)
    selected_run  <- view$run
    view_fit_type <- view$type
    view_is_ultra <- view$is_ultra

    shinyjs::hideElement("button_saveChanges")
    output$verbatimTextOutput_runParams <- renderText({
      ultra_tag <- if (isTRUE(view_is_ultra)) "\n[ultra run -- view only]" else ""
      if (view_fit_type == "Hisens") {
        paste0("purity: ", selected_run$hisens_run_Purity[1], ", ",
               "ploidy: ", selected_run$hisens_run_Ploidy[1], ", ",
               "dipLogR: ", selected_run$hisens_run_dipLogR[1], "\n",
               "facets_lib: ", selected_run$hisens_run_version[1], ultra_tag)
      } else {
        paste0("purity: ", selected_run$purity_run_Purity[1], ", ",
               "ploidy: ", selected_run$purity_run_Ploidy[1], ", ",
               "dipLogR: ", selected_run$purity_run_dipLogR[1], "\n",
               "facets_lib: ", selected_run$purity_run_version[1], "\n",
               "alt dipLogR: ", selected_run$purity_run_alBalLogR[1])
      }
    })

    output$datatable_cncf <- DT::renderDataTable({
      cncf_data <-
        cncf_table_or_notify(view_fit_type, selected_run)
      # cncf_table_or_notify() already explained the failure in its own modal.
      if (is.null(cncf_data)) { return(NULL) }
      if ( dim(cncf_data)[1] == 0 ){
        showModal(modalDialog( title = "CNCF file missing", "Invalid CNCF file" ))
        return()
      }
      DT::datatable(cncf_data,
                    selection=list(mode='single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_cncf"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })

    output$datatable_geneLevel <- DT::renderDataTable({
      data <- processed_geneLevel_data()

      if (is.null(data)) return(NULL)

      # Subset the data based on selected columns, but only select columns that exist in the data
      selected_cols <- intersect(c(input$selectedColumns_sample1, input$selectedColumns_sample2), names(data))
      if (!is.null(selected_cols) && length(selected_cols) > 0) {
        data <- data[, selected_cols, drop = FALSE]
      }

      DT::datatable(data,
                    selection = list(mode = 'single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_geneLevel"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })



    output$datatable_armLevel <- DT::renderDataTable({
      data <- processed_armLevel_data()

      if (is.null(data)) return(NULL)

      # Subset the data based on selected columns
      selected_cols <- intersect(c(input$selectedColumns_sample1_armLevel, input$selectedColumns_sample2_armLevel), names(data))
      if (!is.null(selected_cols) && length(selected_cols) > 0) {
        data <- data[, selected_cols, drop = FALSE]
      }

      DT::datatable(data,
                    selection = list(mode = 'single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_armLevel"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })


    output$editableSegmentsTable <- rhandsontable::renderRHandsontable({
      cncf_data <-
        cncf_table_or_notify(view_fit_type, selected_run) %>%
        data.frame()
      # cncf_table_or_notify() already explained the failure in its own modal.
      if (is.null(cncf_data)) { return(NULL) }
      if ( dim(cncf_data)[1] == 0 ){
        showModal(modalDialog( title = "CNCF file missing", "Invalid CNCF file" ))
        return()
      }
      if (!is.null(cncf_data)) {
        rhandsontable::rhandsontable(cncf_data,
                                     useTypes=FALSE, stretchH = "all") %>%
          rhandsontable::hot_table(columnSorting = TRUE,
                    highlightRow = TRUE,
                    highlightCol = TRUE)
      }
    })

    observe({
      if(!is.null(input$editableSegmentsTable$changes$changes)){
        shinyjs::show("button_saveChanges")
      }
    })

    output$imageOutput_pngImage1 <- renderImage({
      if (view_fit_type == "Hisens") {
        png_filename = paste0(selected_run$hisens_run_prefix[1], ".CNCF.png")
      } else {
        png_filename = paste0(selected_run$purity_run_prefix[1], ".CNCF.png")
      }
      if (!file.exists(png_filename)) {
        png_filename = gsub("\\.CNCF", "", png_filename)
      }
      # Neither the .CNCF.png nor its plain fallback exists: say so rather than
      # rendering a broken image with no explanation.
      problem <- fp_describe_file_problem(png_filename)
      if (!is.na(problem)) {
        showModal(modalDialog(
          title = "Cannot open the FACETS plot",
          paste0(if (is.na(png_filename)) "(no plot path resolved for this run)" else png_filename,
                 "\n\n", problem), easyClose = TRUE))
        return(list(src = "", width = 0, height = 0))
      }
      # Size from the image itself: classic 650x800 for the standard suite's
      # plots, the image's own aspect for facets-suite-2n's wider ones.
      sz <- png_display_size(png_filename)
      # ...and tell the dynamic-dipLogR overlay where this plot's copy-number
      # panel is and what its axis means (the two suites differ in both).
      send_cnlr_calibration(png_filename, view_fit_type, selected_run)
      list(src = png_filename, contentType = 'image/png', width = sz$width, height = sz$height)
    },
    deleteFile = FALSE)

    #output$plotOutput_closeup <- renderPlot ({
    #  list(src="", width=0, height=0)
    #})
    updateCloseups()
  })


  observeEvent(input$radioGroupButton_fitType_compare, {

    if (input$selectInput_selectFit_compare == "Not selected") {
      return(NULL)
    }

    if (values$show_fit_type_compare != "" & input$radioGroupButton_fitType != values$show_fit_type_compare) {
      shinyWidgets::updateRadioGroupButtons(session, "radioGroupButton_fitType_compare", selected=values$show_fit_type_compare)
      return(NULL)
    }
    values$show_fit_type_compare = ""

    output$verbatimTextOutput_runParams_compare <- renderText({})
    output$imageOutput_pngImage2 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)

    selected_run <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]
    selected_run_compare <- values$sample_runs_compare[which(values$sample_runs_compare$fit_name == paste0(input$selectInput_selectFit_compare)),]
    # Defensive: a stale 'Ultra' on the compare pane (see the main pane's guard).
    if (identical(input$radioGroupButton_fitType_compare, 'Ultra') &&
        !(isTRUE(values$is_2n_compare) && authorized_full())) {
      shinyWidgets::updateRadioGroupButtons(session, "radioGroupButton_fitType_compare", selected = "Hisens")
      return(NULL)
    }

    # Each pane resolves independently: the main pane may be standard while the
    # compare pane is 2n (or vice versa), and the two may sit on different
    # classes of the same pair.
    view1 <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                 input$radioGroupButton_fitType)
    view2 <- resolve_view_run_2n(values$sample_runs_compare, input$selectInput_selectFit_compare,
                                 input$radioGroupButton_fitType_compare)
    selected_run          <- view1$run
    selected_run_compare  <- view2$run
    view_fit_type         <- view1$type
    view_fit_type_compare <- view2$type

    shinyjs::hideElement("button_saveChanges")
    output$verbatimTextOutput_runParams_compare <- renderText({
      if (view_fit_type_compare == "Hisens") {
        paste0("purity: ", selected_run_compare$hisens_run_Purity[1], ", ",
               "ploidy: ", selected_run_compare$hisens_run_Ploidy[1], ", ",
               "dipLogR: ", selected_run_compare$hisens_run_dipLogR[1], "\n",
               "facets_lib: ", selected_run_compare$hisens_run_version[1])
      } else {
        paste0("purity: ", selected_run_compare$purity_run_Purity[1], ", ",
               "ploidy: ", selected_run_compare$purity_run_Ploidy[1], ", ",
               "dipLogR: ", selected_run_compare$purity_run_dipLogR[1], "\n",
               "facets_lib: ", selected_run_compare$purity_run_version[1], "\n",
               "alt dipLogR: ", selected_run_compare$purity_run_alBalLogR[1])
      }
    })

    output$datatable_cncf <- DT::renderDataTable({
      cncf_data1 <- cncf_table_or_notify(view_fit_type, selected_run)
      cncf_data2 <- cncf_table_or_notify(view_fit_type_compare, selected_run_compare)

      # cncf_table_or_notify() already explained the failure in its own modal.
      if (is.null(cncf_data1) || is.null(cncf_data2)) { return(NULL) }
      if (dim(cncf_data1)[1] == 0 || dim(cncf_data2)[1] == 0) {
        showModal(modalDialog(title = "CNCF file missing", "Invalid CNCF file"))
        return()
      }

      combined_data <- rbind(cncf_data1, cncf_data2)

      DT::datatable(combined_data,
                    selection = list(mode = 'single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_cncf"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })


    output$datatable_geneLevel <- DT::renderDataTable({
      data <- processed_geneLevel_data()

      if (is.null(data)) return(NULL)

      # Subset the data based on selected columns, but only select columns that exist in the data
      selected_cols <- intersect(c(input$selectedColumns_sample1, input$selectedColumns_sample2), names(data))
      if (!is.null(selected_cols) && length(selected_cols) > 0) {
        data <- data[, selected_cols, drop = FALSE]
      }

      DT::datatable(data,
                    selection = list(mode = 'single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_geneLevel"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })


    output$datatable_armLevel <- DT::renderDataTable({
      data <- processed_armLevel_data()

      if (is.null(data)) return(NULL)

      # Subset the data based on selected columns
      selected_cols <- intersect(c(input$selectedColumns_sample1_armLevel, input$selectedColumns_sample2_armLevel), names(data))
      if (!is.null(selected_cols) && length(selected_cols) > 0) {
        data <- data[, selected_cols, drop = FALSE]
      }

      DT::datatable(data,
                    selection = list(mode = 'single'),
                    options = list(
                      columnDefs = list(
                        list(targets = "_all", className = 'dt-center')
                      ),
                      search = keep_dt_search("datatable_armLevel"),
                      pageLength = 50,
                      rownames = FALSE
                    ))
    })


    output$editableSegmentsTable <- rhandsontable::renderRHandsontable({
      cncf_data1 <- cncf_table_or_notify(view_fit_type, selected_run) %>%
        data.frame()
      cncf_data2 <- cncf_table_or_notify(view_fit_type_compare, selected_run_compare) %>%
        data.frame()

      # cncf_table_or_notify() already explained the failure in its own modal.
      if (is.null(cncf_data1) || is.null(cncf_data2)) { return(NULL) }
      if (dim(cncf_data1)[1] == 0 || dim(cncf_data2)[1] == 0) {
        showModal(modalDialog(title = "CNCF file missing", "Invalid CNCF file"))
        return()
      }

      combined_cncf_data <- rbind(cncf_data1, cncf_data2)

      if (!is.null(combined_cncf_data)) {
        rhandsontable::rhandsontable(combined_cncf_data, useTypes = FALSE, stretchH = "all") %>%
          rhandsontable::hot_table(columnSorting = TRUE,
                                   highlightRow = TRUE,
                                   highlightCol = TRUE)
      }
    })

    observe({
      if(!is.null(input$editableSegmentsTable$changes$changes)){
        shinyjs::show("button_saveChanges")
      }
    })

    output$imageOutput_pngImage2 <- renderImage({
      if (view_fit_type_compare == "Hisens") {
        png_filename = paste0(selected_run_compare$hisens_run_prefix[1], ".CNCF.png")
      } else {
        png_filename = paste0(selected_run_compare$purity_run_prefix[1], ".CNCF.png")
      }
      if (!file.exists(png_filename)) {
        png_filename = gsub("\\.CNCF", "", png_filename)
      }
      # Neither the .CNCF.png nor its plain fallback exists: say so rather than
      # rendering a broken image with no explanation.
      problem <- fp_describe_file_problem(png_filename)
      if (!is.na(problem)) {
        showModal(modalDialog(
          title = "Cannot open the FACETS plot",
          paste0(if (is.na(png_filename)) "(no plot path resolved for this run)" else png_filename,
                 "\n\n", problem), easyClose = TRUE))
        return(list(src = "", width = 0, height = 0))
      }
      sz <- png_display_size(png_filename)
      list(src = png_filename, contentType = 'image/png', width = sz$width, height = sz$height)
    },
    deleteFile = FALSE)

    updateCloseups()
  })


  observeEvent(input$button_saveChanges, {
    if (read_only_block("Segment edits")) return()
    if(is.null(input$editableSegmentsTable$changes$changes)){
      return(NULL)
    }
    # Ultra runs are view-only (rule 15): never write an edited cncf against one.
    if (identical(input$radioGroupButton_fitType, 'Ultra')) {
      showModal(modalDialog(
        title = "Not saved",
        "Ultra runs are view-only. Switch to Purity or Hisens to edit segments."
      ))
      return(NULL)
    }

    selected_run <- values$sample_runs[which(values$sample_runs$fit_name == paste0(input$selectInput_selectFit)),]
    df <- rhandsontable::hot_to_r(input$editableSegmentsTable)

    if (input$radioGroupButton_fitType == "Hisens") {
      run_prefix = selected_run$hisens_run_prefix[1]
    } else {
      run_prefix = selected_run$purity_run_prefix[1]
    }
    if ( file.exists(paste0(run_prefix, ".cncf.edited.txt"))) {
      cncf_filename = paste0(run_prefix, ".cncf.edited.txt")
    } else {
      cncf_filename = paste0(run_prefix, ".cncf.txt")
    }
    df <-
      fread(cncf_filename) %>%
      dplyr::select(-(tcn:lcn.em)) %>%
      dplyr::left_join(df %>% data.table %>% dplyr::select(chrom, loc.start, loc.end, seg, tcn:lcn.em),
                by=c( "chrom", "loc.start", "loc.end", "seg"))
    write.table(df, paste0(run_prefix, ".cncf.edited.txt"), quote=F, row.names=F, sep="\t")

    shinyjs::hideElement("button_saveChanges")
  })


  observeEvent(input$button_closeUpView, {
    updateCloseups();
  })

  updateCloseups <- function() {

    if (input$selectInput_selectFit == "Not selected") {
      output$verbatimTextOutput_runParams <- renderText({})
      output$imageOutput_pngImage1 <- renderImage({ list(src="", width=0, height=0)}, deleteFile=FALSE)
      return(NULL)
    }

    view1 <- resolve_view_run_2n(values$sample_runs, input$selectInput_selectFit,
                                 input$radioGroupButton_fitType)
    selected_run  <- view1$run
    view_fit_type <- view1$type

    if(input$compareFitsCheck)
    {
      view2 <- resolve_view_run_2n(values$sample_runs_compare, input$selectInput_selectFit_compare,
                                   input$radioGroupButton_fitType_compare)
      selected_run_compare  <- view2$run
      view_fit_type_compare <- view2$type
    }

    selected_gene = input$textInput_geneForCloseup
    values$selected_closeup_gene = input$textInput_geneForCloseup
    if (selected_gene == "") {
      #showModal(modalDialog( title = "No action", "Enter a gene name to get the closeup" ))
      return(NULL)
    }


    if(input$compareFitsCheck)
    {
      output$plotOutput_closeup <- renderPlot ({
        if (view_fit_type == "Hisens") {
          rdata_file = paste0(selected_run$hisens_run_prefix[1], ".Rdata")
          rdata_file_compare = paste0(selected_run_compare$hisens_run_prefix[1], ".Rdata")
        } else {
          rdata_file = paste0(selected_run$purity_run_prefix[1], ".Rdata")
          rdata_file_compare = paste0(selected_run_compare$purity_run_prefix[1], ".Rdata")
        }

        # A missing/unreadable .Rdata is reported, not thrown.
        for (f in c(rdata_file, rdata_file_compare)) {
          problem <- fp_describe_file_problem(f)
          if (!is.na(problem)) {
            showModal(modalDialog(
              title = "Cannot open the FACETS output (.Rdata)",
              paste0(if (is.na(f)) "(no .Rdata path resolved for this run)" else f,
                     "\n\n", problem), easyClose = TRUE))
            return(NULL)
          }
        }

        load(rdata_file)
        out1 <- out
        fit1 <- fit

        load(rdata_file_compare)
        out2 <- out
        fit2 <- fit

        closeup_output1 <- close.up(out1, fit1, gene.name=selected_gene,
                                    cached.gene.path =
                                      system.file("data/Homo_sapiens.GRCh37.75.gene_positions.txt",
                                                  package="facetsPreview"))

        closeup_output2 <- close.up(out2, fit2, gene.name=selected_gene,
                                    cached.gene.path =
                                      system.file("data/Homo_sapiens.GRCh37.75.gene_positions.txt",
                                                  package="facetsPreview"))

        header1 <- grid::textGrob(pane_label_2n(selected_run, values$is_2n, values$fit_class), gp=grid::gpar(fontsize=14, fontface="bold"))
        header2 <- grid::textGrob(pane_label_2n(selected_run_compare, values$is_2n_compare, values$fit_class_compare),, gp=grid::gpar(fontsize=14, fontface="bold"))

        # Combine the plots from both datasets
        plot1 <- gridExtra::grid.arrange(
          closeup_output1$cnlr, closeup_output1$valor,
          closeup_output1$icnem, closeup_output1$cfem,
          ncol = 1,
          top = paste0(pane_label_2n(selected_run, values$is_2n, values$fit_class),
                       ": ", selected_gene,
                       " | ", closeup_output1$chrom,
                       ":", closeup_output1$start,
                       "-", closeup_output1$end)
        )

        # Create the plot for Dataset 2
        plot2 <- gridExtra::grid.arrange(
          closeup_output2$cnlr, closeup_output2$valor,
          closeup_output2$icnem, closeup_output2$cfem,
          ncol = 1,
          top = paste0(pane_label_2n(selected_run_compare, values$is_2n_compare, values$fit_class_compare),
                       ": ", selected_gene,
                       " | ", closeup_output2$chrom,
                       ":", closeup_output2$start,
                       "-", closeup_output2$end)
        )

        # Render both plots side by side with headers
        gridExtra::grid.arrange(plot1, plot2, ncol = 2)
      })
    }
    else
    {
      output$plotOutput_closeup <- renderPlot ({
        if (view_fit_type == "Hisens") {
          rdata_file = paste0(selected_run$hisens_run_prefix[1], ".Rdata")
        } else {
          rdata_file = paste0(selected_run$purity_run_prefix[1], ".Rdata")
        }
        problem <- fp_describe_file_problem(rdata_file)
        if (!is.na(problem)) {
          showModal(modalDialog(
            title = "Cannot open the FACETS output (.Rdata)",
            paste0(if (is.na(rdata_file)) "(no .Rdata path resolved for this run)" else rdata_file,
                   "\n\n", problem), easyClose = TRUE))
          return(NULL)
        }

        load(rdata_file)
        closeup_output <- close.up(out, fit, gene.name=selected_gene,
                                   cached.gene.path =
                                     system.file("data/Homo_sapiens.GRCh37.75.gene_positions.txt",
                                                 package="facetsPreview"))
        gridExtra::grid.arrange(closeup_output$cnlr,
                                closeup_output$valor,
                                closeup_output$icnem,
                                closeup_output$cfem,
                                ncol=1, nrow=4, top = paste0(selected_gene,
                                                             " ", closeup_output$chrom,
                                                             ":", closeup_output$start,
                                                             "-", closeup_output$end))
      })
    }
  }

  # Observe changes to the remote refit switch
  observeEvent(input$session_remote_refit, {
    if (is_vm_mode()) {
      shinyWidgets::updateSwitchInput(session, "session_remote_refit", value = FALSE)
      return()
    }

    if (!input$session_remote_refit && !validate_path(input$remote_refit_path)) {
      updateTextInput(session, "remote_refit_path", value = "/juno/work/ccs/shared/resources/fp/")
    }

    mount_refit_path <- input$mount_refit_path

    # Normalize the mount_refit_path by removing any trailing slash
    normalized_mount_refit_path <- sub("/+$", "", mount_refit_path)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    # Look for a match in mount paths
    matched_row <- mount_df[mount_df$normalized_local_path == normalized_mount_refit_path, ]

    # If no valid mount path is found, set the switch to false
    if (nrow(matched_row) == 0) {
      shinyWidgets::updateSwitchInput(session, "session_remote_refit", value = FALSE)
    }
  })


  # Observe changes to the impact switch
  observeEvent(input$session_switch_impact, {
    if (is_vm_mode()) {
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)
      return()
    }

    if (!input$session_switch_impact && !validate_path(input$remote_path_impact)) {
      updateTextInput(session, "remote_path_impact", value = "/juno/work/ccs/shared/resources/impact/facets/all/")
    }

    # Check if the mount_refit_path is invalid and set the switch to false
    repository_path_impact <- input$repository_path_impact
    print(c("repository_path_impact: ", repository_path_impact))


    # Normalize the repository_path_impact by removing any trailing slash
    normalized_repository_path_impact <- sub("/+$", "", repository_path_impact)
    print(c("repository_path_impact: ",repository_path_impact))
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)
    print(mount_df)

    # Look for a match in mount paths
    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_impact, ]

    # If no valid mount path is found, set the switch to false
    if (nrow(matched_row) == 0) {
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = FALSE)
    }
  })



  # Observe changes to the tempo switch
  observeEvent(input$session_switch_tempo, {
    if (is_vm_mode()) {
      shinyWidgets::updateSwitchInput(session, "session_switch_tempo", value = FALSE)
      return()
    }

    if (!input$session_switch_tempo && !validate_path(input$remote_path_tempo)) {
      updateTextInput(session, "remote_path_tempo", value = "/juno/work/ccs/")
    }

    # Check if the mount_refit_path is invalid and set the switch to false
    repository_path_tempo <- input$repository_path_tempo

    # Normalize the repository_path_tempo by removing any trailing slash
    normalized_repository_path_tempo <- sub("/+$", "", repository_path_tempo)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    # Look for a match in mount paths
    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_tempo, ]

    # If no valid mount path is found, set the switch to false
    if (nrow(matched_row) == 0) {
      shinyWidgets::updateSwitchInput(session, "session_switch_tempo", value = FALSE)
    }
  })


  # Observe changes to the tcga switch
  observeEvent(input$session_switch_tcga, {
    if (is_vm_mode()) {
      shinyWidgets::updateSwitchInput(session, "session_switch_tcga", value = FALSE)
      return()
    }

    if (!input$session_switch_tcga && !validate_path(input$remote_path_tcga)) {
      updateTextInput(session, "remote_path_tcga", value = "/juno/work/ccs/shared/resources/tcga/facets/all/")
    }

    # Check if the mount_refit_path is invalid and set the switch to false
    repository_path_tcga <- input$repository_path_tcga

    # Normalize the repository_path_tcga by removing any trailing slash
    normalized_repository_path_tcga <- sub("/+$", "", repository_path_tcga)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    # Look for a match in mount paths
    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_tcga, ]

    # If no valid mount path is found, set the switch to false
    if (nrow(matched_row) == 0) {
      shinyWidgets::updateSwitchInput(session, "session_switch_tcga", value = FALSE)
    }
  })


  # Regular expression for validating paths, considering empty paths as valid
  valid_path_regex <- "^(/[^/ ]*)+/?$|^~(/[^/ ]*)*|^$"

  # Function to validate a path
  validate_path <- function(path) {
    grepl(valid_path_regex, path)
  }

  ensure_trailing_slash <- function(path) {
    if (nchar(path) > 0 && substr(path, nchar(path), nchar(path)) != "/") {
      return(paste0(path, "/"))
    }
    return(path)
  }

  clean_and_ensure_trailing_slash <- function(path) {
    path <- trimws(path)  # Strip whitespace from both sides
    if (nchar(path) > 0 && substr(path, nchar(path), nchar(path)) != "/") {
      return(paste0(path, "/"))
    }
    return(path)
  }

  get_mount_info <- function() {
    if (identical(Sys.getenv("FP_MODE", ""), "vm")) {
      # In VM we purposely report NO mounts so nothing tries to translate paths
      return(data.frame(remote_path=character(), local_path=character(), stringsAsFactors=FALSE))
    }

    if (is_vm_mode()) {
      return(data.frame(remote_path=character(), local_path=character(), stringsAsFactors=FALSE))
    }

    # Define the path to the .fp_mount.dat file
    fp_mount_file <- path.expand("~/.fp_mount.dat")

    # Initialize a data frame to store the parsed paths
    mount_df <- data.frame(remote_path = character(), local_path = character(), stringsAsFactors = FALSE)

    # Function to parse a single line into remote_path and local_path
    parse_mount_line <- function(line) {
      path_regex <- "(^.+):(/juno/[^ ]+) on ([^ ]+) "
      matches <- regmatches(line, regexec(path_regex, line))
      if (length(matches[[1]]) == 4) {  # Ensure we have the correct number of parts
        remote_path <- ensure_trailing_slash(matches[[1]][3])
        local_path <- ensure_trailing_slash(matches[[1]][4])
        return(data.frame(remote_path = remote_path, local_path = local_path, stringsAsFactors = FALSE))
      }
      return(NULL)
    }

    # Check if ~/.fp_mount.dat exists and read it if it does
    if (file.exists(fp_mount_file)) {
      file_output <- readLines(fp_mount_file)
      for (line in file_output) {
        if (grepl("/juno/work/", line)) {
          parsed_data <- parse_mount_line(line)
          if (!is.null(parsed_data)) {
            mount_df <- rbind(mount_df, parsed_data)
          }
        }
      }
    }

    # Execute the "mount" command and capture its output
    mount_output <- system("mount", intern = TRUE)

    # Loop through each line in the mount output and append to the data frame
    for (line in mount_output) {
      if (grepl("/juno/work/", line)) {
        parsed_data <- parse_mount_line(line)
        if (!is.null(parsed_data)) {
          mount_df <- rbind(mount_df, parsed_data)
        }
      }
    }

    #print(mount_df)
    return(mount_df)
  }

  # Function to normalize paths and update input fields so we can handle relative paths.
  normalize_and_update_path <- function(input_id) {
    path <- input[[input_id]]
    if (startsWith(path, "~")) {
      path <- normalizePath(path, mustWork = FALSE)
    }
    path <- clean_and_ensure_trailing_slash(path)
    updateTextInput(session, input_id, value = path)
    return(path)
  }


  observeEvent(input$update_session, {
    # -------- helpers --------
    `%||%` <- function(a, b) if (!is.null(a) && nzchar(a)) a else b
    is_vm_mode <- function() identical(Sys.getenv("FP_MODE", ""), "vm")

    # Use your normalizer if present to reflect cleaned values back into the UI
    norm <- function(id) {
      if (exists("normalize_and_update_path", mode = "function")) {
        return(normalize_and_update_path(id))
      }
      input[[id]] %||% ""
    }

    is_valid_path <- function(p) {
      p <- p %||% ""
      if (!nzchar(p)) return(FALSE)
      if (exists("validate_path", mode = "function")) {
        return(isTRUE(tryCatch(validate_path(p), error = function(e) FALSE)))
      }
      dir.exists(p) || file.exists(p)
    }

    # Restricted roots:
    # - VM: come from global.config (put into options("fp.restricted_paths") during init)
    # - Local: your legacy restricted_paths vector (if present), else sane default
    restricted_roots <- if (is_vm_mode()) {
      getOption("fp.restricted_paths", default = character(0))
    } else {
      if (exists("get_restricted_paths", mode = "function")) get_restricted_paths() else {
        if (exists("restricted_paths")) restricted_paths else c("/juno/work/ccs/shared/resources/")
      }
    }

    is_restricted <- function(p) {
      if (!nzchar(p) || !length(restricted_roots)) return(FALSE)
      pp <- normalizePath(p, mustWork = FALSE)
      any(startsWith(pp, normalizePath(restricted_roots, mustWork = FALSE)))
    }

    # VM repo defaults placed into options("fp.default_repo_paths") during init
    get_vm_repo_defaults <- function() {
      d <- getOption("fp.default_repo_paths", default = NULL)
      if (is.null(d)) list(impact = "", tcga = "", tempo = "") else d
    }

    # -------- read + normalize inputs; reflect to UI --------
    personal_storage_path  <- norm("personal_storage_path")
    mount_refit_path       <- norm("mount_refit_path")
    remote_refit_path      <- norm("remote_refit_path")

    repository_path_impact <- norm("repository_path_impact")
    remote_path_impact     <- norm("remote_path_impact")

    repository_path_tempo  <- norm("repository_path_tempo")
    remote_path_tempo      <- norm("remote_path_tempo")

    repository_path_tcga   <- norm("repository_path_tcga")
    remote_path_tcga       <- norm("remote_path_tcga")

    # Mirror normalized values (no-ops if norm() already did it)
    updateTextInput(session, "personal_storage_path",  value = personal_storage_path)
    updateTextInput(session, "mount_refit_path",       value = mount_refit_path)
    updateTextInput(session, "remote_refit_path",      value = remote_refit_path)

    updateTextInput(session, "repository_path_impact", value = repository_path_impact)
    updateTextInput(session, "remote_path_impact",     value = remote_path_impact)

    updateTextInput(session, "repository_path_tempo",  value = repository_path_tempo)
    updateTextInput(session, "remote_path_tempo",      value = remote_path_tempo)

    updateTextInput(session, "repository_path_tcga",   value = repository_path_tcga)
    updateTextInput(session, "remote_path_tcga",       value = remote_path_tcga)

    # Current toggle states
    sw_use_mount_impact <- isTRUE(input$session_switch_impact)
    sw_use_mount_tempo  <- isTRUE(input$session_switch_tempo)
    sw_use_mount_tcga   <- isTRUE(input$session_switch_tcga)
    sw_use_mount_refit  <- isTRUE(input$session_remote_refit)

    auth_password <- input$auth_password %||% ""

    # -------- VM short-circuit: fill from global.config; identity mapping; switches OFF --------
    if (is_vm_mode()) {
      defs <- get_vm_repo_defaults()

      if (!nzchar(repository_path_impact)) repository_path_impact <- defs$impact
      if (!nzchar(repository_path_tcga))   repository_path_tcga   <- defs$tcga
      if (!nzchar(repository_path_tempo))  repository_path_tempo  <- defs$tempo

      # Remote == Local in VM
      remote_path_impact <- repository_path_impact
      remote_path_tcga   <- repository_path_tcga
      remote_path_tempo  <- repository_path_tempo
      remote_refit_path  <- mount_refit_path

      # Force all switches OFF in VM
      sw_use_mount_impact <- FALSE
      sw_use_mount_tempo  <- FALSE
      sw_use_mount_tcga   <- FALSE
      sw_use_mount_refit  <- FALSE
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)
      shinyWidgets::updateSwitchInput(session, "session_switch_tempo",  value = FALSE)
      shinyWidgets::updateSwitchInput(session, "session_switch_tcga",   value = FALSE)
      shinyWidgets::updateSwitchInput(session, "session_remote_refit",  value = FALSE)

      # Reflect possibly-filled defaults
      updateTextInput(session, "repository_path_impact", value = repository_path_impact)
      updateTextInput(session, "remote_path_impact",     value = remote_path_impact)
      updateTextInput(session, "repository_path_tempo",  value = repository_path_tempo)
      updateTextInput(session, "remote_path_tempo",      value = remote_path_tempo)
      updateTextInput(session, "repository_path_tcga",   value = repository_path_tcga)
      updateTextInput(session, "remote_path_tcga",       value = remote_path_tcga)
      updateTextInput(session, "remote_refit_path",      value = remote_refit_path)

    } else {
      # -------- LOCAL: auto-detect mounts; if repo == a local mount root, flip switch ON & fill remote --------
      if (exists("get_mount_info", mode = "function")) {
        mt <- tryCatch(get_mount_info(), error = function(e) NULL)
        if (is.data.frame(mt) && nrow(mt) > 0) {
          # Helper: if local repo matches a row, flip ON and set remote
          promote_map <- function(repo_path, remote_id, switch_id, switch_flag_name) {
            if (!nzchar(repo_path)) return(invisible(NULL))
            hit <- which(mt$local_path == repo_path)[1]
            if (length(hit) == 1 && !is.na(hit)) {
              rp <- mt$remote_path[hit] %||% ""
              if (nzchar(rp)) {
                updateTextInput(session, remote_id, value = rp)
                shinyWidgets::updateSwitchInput(session, switch_id, value = TRUE)
                # set the local variable switch flags too
                if (switch_flag_name == "impact") sw_use_mount_impact <<- TRUE
                if (switch_flag_name == "tempo")  sw_use_mount_tempo  <<- TRUE
                if (switch_flag_name == "tcga")   sw_use_mount_tcga   <<- TRUE
                if (switch_flag_name == "refit")  sw_use_mount_refit  <<- TRUE
                assign(paste0("remote_path_", switch_flag_name), rp, inherits = TRUE)
              }
            }
          }

          promote_map(repository_path_impact, "remote_path_impact", "session_switch_impact", "impact")
          promote_map(repository_path_tempo,  "remote_path_tempo",  "session_switch_tempo",  "tempo")
          promote_map(repository_path_tcga,   "remote_path_tcga",   "session_switch_tcga",   "tcga")
          promote_map(mount_refit_path,       "remote_refit_path",  "session_remote_refit",  "refit")
        }
      }
    }

    # -------- VALIDATIONS --------
    # Personal storage: allow empty. If provided in LOCAL mode, it must NOT be a mounted remote.
    valid_personal_storage <- (personal_storage_path == "") || is_valid_path(personal_storage_path)
    if (!is_vm_mode() && valid_personal_storage && exists("is_remote_file", mode = "function")) {
      if (isTRUE(tryCatch(is_remote_file(personal_storage_path), error = function(e) FALSE))) {
        showNotification("Personal repository cannot be a mounted directory. Use a local directory instead.",
                         type = "error")
        personal_storage_path <- ""
        updateTextInput(session, "personal_storage_path", value = "")
        valid_personal_storage <- TRUE
      }
    }

    # For each repo group in LOCAL mode:
    # - If Use Mount is OFF, both repo & remote are considered valid (even empty).
    # - If Use Mount is ON, both repo and remote must be non-empty & valid paths.
    # In VM mode we already short-circuited: remote mirrors repo and switches are OFF.
    validate_pair <- function(repo, remote, sw_on) {
      if (!sw_on) return(list(repo = TRUE, remote = TRUE))
      list(
        repo   = nzchar(repo)   && is_valid_path(repo),
        remote = nzchar(remote) && is_valid_path(remote)
      )
    }

    if (!is_vm_mode()) {
      vi <- validate_pair(repository_path_impact, remote_path_impact, sw_use_mount_impact)
      vt <- validate_pair(repository_path_tempo,  remote_path_tempo,  sw_use_mount_tempo)
      vc <- validate_pair(repository_path_tcga,   remote_path_tcga,   sw_use_mount_tcga)
      vr <- validate_pair(mount_refit_path,       remote_refit_path,  sw_use_mount_refit)
    } else {
      # VM: lenient (switches are OFF anyway). Just check repo exists if provided.
      vi <- list(repo = (repository_path_impact == "" || is_valid_path(repository_path_impact)), remote = TRUE)
      vt <- list(repo = (repository_path_tempo  == "" || is_valid_path(repository_path_tempo)),  remote = TRUE)
      vc <- list(repo = (repository_path_tcga   == "" || is_valid_path(repository_path_tcga)),   remote = TRUE)
      vr <- list(repo = is_valid_path(mount_refit_path) || (mount_refit_path == ""),
                 remote = TRUE)
    }

    # Build error message if anything invalid
    if (!all(c(
      valid_personal_storage,
      vi$repo, vi$remote, vt$repo, vt$remote, vc$repo, vc$remote, vr$repo, vr$remote
    ))) {
      msg <- paste(
        c(
          if (!valid_personal_storage) "Invalid or missing local storage path." else NULL,
          if (!vi$repo) "Invalid or missing IMPACT repository path." else NULL,
          if (!vi$remote) "Invalid or missing IMPACT remote path when Use Mount is enabled." else NULL,
          if (!vt$repo) "Invalid or missing TEMPO repository path." else NULL,
          if (!vt$remote) "Invalid or missing TEMPO remote path when Use Mount is enabled." else NULL,
          if (!vc$repo) "Invalid or missing TCGA repository path." else NULL,
          if (!vc$remote) "Invalid or missing TCGA remote path when Use Mount is enabled." else NULL,
          if (!vr$repo) "Invalid or missing mount refit path." else NULL,
          if (!vr$remote) "Invalid or missing remote refit path when Use Mount is enabled." else NULL
        ),
        collapse = "\n"
      )
      showNotification(msg, type = "error", duration = 8)
      return()
    }

    # -------- RESTRICTED PATHS (LOCAL) --------
    restricted_hits <- character(0)
    if (!is_vm_mode()) {
      if (sw_use_mount_impact && nzchar(remote_path_impact) && is_restricted(remote_path_impact)) {
        restricted_hits <- c(restricted_hits, "IMPACT remote")
      }
      if (sw_use_mount_tempo && nzchar(remote_path_tempo) && is_restricted(remote_path_tempo)) {
        restricted_hits <- c(restricted_hits, "TEMPO remote")
      }
      if (sw_use_mount_tcga && nzchar(remote_path_tcga) && is_restricted(remote_path_tcga)) {
        restricted_hits <- c(restricted_hits, "TCGA remote")
      }
      if (sw_use_mount_refit && nzchar(remote_refit_path) && is_restricted(remote_refit_path)) {
        restricted_hits <- c(restricted_hits, "Refit remote")
      }
    }

    # -------- PASSWORD (LOCAL + VM) --------
    if (nzchar(auth_password)) {
      hashed_password <- digest::digest(auth_password, algo = "sha256")

      session_data$auth_password     <- hashed_password
      session_data$password_valid    <- if (identical(hashed_password, valid_hashed_password)) 1 else 0
      session_data$password_personal <- if (identical(hashed_password, valid_personal_password)) 1 else 0

      if (session_data$password_valid == 1) {
        showNotification("Authenticated for full access.", type = "message")
      }
      if (session_data$password_personal == 1) {
        showNotification("Authenticated for personal refits.", type = "message")
      }
      if (session_data$password_valid != 1 && session_data$password_personal != 1) {
        showNotification("Invalid password.", type = "error")
      }
    } else {
      session_data$password_valid    <- 0
      session_data$password_personal <- 0
    }

    # If there are restricted hits and the user is NOT authenticated, show a single error (local only info)
    if (length(restricted_hits) > 0 && session_data$password_valid != 1) {
      showNotification(
        paste0("Restricted path(s): ", paste(restricted_hits, collapse = ", "),
               ". Authenticate on the Session tab to enable access."),
        type = "error", duration = 8
      )
    }


    # -------- persist reactive + write TSV session file --------
    session_data$personal_storage_path <- personal_storage_path

    session_data$mount_refit_path       <- mount_refit_path
    session_data$remote_refit_path      <- remote_refit_path
    session_data$session_remote_refit   <- sw_use_mount_refit

    session_data$repository_path_impact <- repository_path_impact
    session_data$remote_path_impact     <- remote_path_impact
    session_data$session_switch_impact  <- sw_use_mount_impact

    session_data$repository_path_tempo  <- repository_path_tempo
    session_data$remote_path_tempo      <- remote_path_tempo
    session_data$session_switch_tempo   <- sw_use_mount_tempo

    session_data$repository_path_tcga   <- repository_path_tcga
    session_data$remote_path_tcga       <- remote_path_tcga
    session_data$session_switch_tcga    <- sw_use_mount_tcga

    # Store plain text password in the TSV like before (your reader re-hashes later where needed)
    session_data$auth_password <- auth_password

    out_df <- data.frame(
      personal_storage_path = session_data$personal_storage_path %||% "",
      mount_refit_path      = session_data$mount_refit_path %||% "",
      remote_refit_path     = session_data$remote_refit_path %||% "",
      session_remote_refit  = session_data$session_remote_refit %||% FALSE,

      repository_path_impact = session_data$repository_path_impact %||% "",
      remote_path_impact     = session_data$remote_path_impact %||% "",
      session_switch_impact  = session_data$session_switch_impact %||% FALSE,

      repository_path_tempo  = session_data$repository_path_tempo %||% "",
      remote_path_tempo      = session_data$remote_path_tempo %||% "",
      session_switch_tempo   = session_data$session_switch_tempo %||% FALSE,

      repository_path_tcga   = session_data$repository_path_tcga %||% "",
      remote_path_tcga       = session_data$remote_path_tcga %||% "",
      session_switch_tcga    = session_data$session_switch_tcga %||% FALSE,

      auth_password          = session_data$auth_password %||% "",
      password_valid         = session_data$password_valid %||% 0,
      password_personal      = session_data$password_personal %||% 0,
      stringsAsFactors = FALSE
    )

    write.table(out_df,
                file = fp_session_path(),
                sep = "\t", row.names = FALSE, col.names = TRUE, quote = FALSE)

    showNotification(paste0("Session data saved to ", fp_session_path()),
                     type = "message", duration = 3)
  })





  observeEvent(input$continue_session, {
    # Simulate a click on the update_session button
    shinyjs::click("update_session")

    if (is_vm_mode()) {
      updateTextInput(session, "remote_path_impact", value = input$repository_path_impact %||% "")
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)

      session_data$repository_path_impact <- input$repository_path_impact %||% ""
      session_data$remote_path_impact     <- input$repository_path_impact %||% ""
      session_data$session_switch_impact  <- FALSE
    }

    # Move to the next tab after a short delay to ensure the update_session logic runs first
    later::later(function() {
      updateTabsetPanel(session, "navbarPage1", selected = "tabPanel_sampleInput")
    }, delay = 0.1)  # Adjust the delay as necessary
  })

  observeEvent(input$personal_storage_path, {
    personal_storage_path <- input$personal_storage_path

    if (personal_storage_path == "") {
      shinyjs::hide("invalid_path_message")
      return(NULL)
    }

    # Validate the path and show/hide the error message and create folder button
    if (!validate_path(personal_storage_path) || !dir.exists(personal_storage_path)) {
      shinyjs::show("invalid_path_message")
      shinyjs::show("create_folder_button_container")
    } else {
      shinyjs::hide("invalid_path_message")
      shinyjs::hide("create_folder_button_container")
    }
  })


  # Where a sample's counts file lives. For a 2n sample the run row's path is
  # the CLASS subtree (<pair>/research), but the counts file is a property of
  # the pair and sits one level up, named after the pair tag. Standard samples
  # resolve to themselves.
  counts_search_dir <- function(run_path) {
    id <- sample_identity_2n(run_path)
    if (isTRUE(id$is_2n) && !is.na(id$pair_dir)) id$pair_dir else run_path
  }

  # list.files() also returns subdirectories, which used to let a fallback
  # hand a directory (e.g. <class>/default) to the refit as its counts file.
  regular_files <- function(paths) paths[nzchar(paths) & !dir.exists(paths)]

  set_default_countFile <- function() {
    selected_run <- get_selected_run(values$sample_runs)

    run_path <- selected_run$path[1]
    row <- manifest_row_for(input$selectInput_selectSample, values$loaded_path)
    sample_id <- if (is.null(row)) input$selectInput_selectSample else as.character(row$sample_id[1])
    search_dir <- counts_search_dir(run_path)

    # Update the select counts file button.
    roots <- c(current_run = search_dir)
    shinyFiles::shinyFileChoose(input, "fileInput_pileup", roots = roots, filetypes = c('dat', 'gz'))

    # Try to find files that match the expected pattern for countsMerged files
    counts_file_name <- glue::glue("{search_dir}/countsMerged____{sample_id}.dat.gz")

    if (file.exists(counts_file_name)) {
      selected_counts_file(counts_file_name)
    } else {
      # If no file matches the exact pattern, look for any file with "count" in the name
      files_in_directory <- regular_files(list.files(search_dir, pattern = "count", full.names = TRUE, ignore.case = TRUE))

      if (length(files_in_directory) > 0) {
        selected_counts_file(files_in_directory[1])
      } else {
        gz_files_in_directory <- regular_files(list.files(search_dir, pattern = "\\.gz$", full.names = TRUE))

        if (length(gz_files_in_directory) > 0) {
          selected_counts_file(gz_files_in_directory[1])
        } else {
          all_files_in_directory <- regular_files(list.files(search_dir, full.names = TRUE))

          if (length(all_files_in_directory) > 0) {
            selected_counts_file(all_files_in_directory[1])
          }

          # Show a notification that no suitable counts files were found, at this point its the user's problem.
          showNotification(paste0("No suitable countsMerged or .gz files found in the run directory at ",search_dir), type = "warning")
        }
      }
    }
  }


  get_selected_run <- function(sample_runs) {
    # Check the number of rows in sample_runs
    if (nrow(sample_runs) == 1) {
      # If only one row, return that one
      selected_run <- sample_runs
    } else {
      # If more than one row, try to filter for 'default'
      selected_run <- sample_runs %>%
        filter(fit_name == 'default') %>%
        head(n = 1)

      # If no exact 'default' match, look for any fit_name containing 'default'
      if (nrow(selected_run) == 0) {
        selected_run <- sample_runs %>%
          filter(grepl('default', fit_name, ignore.case = TRUE)) %>%
          head(n = 1)
      }

      # If still no match, use the first row
      if (nrow(selected_run) == 0) {
        selected_run <- sample_runs %>% head(n = 1)
      }
    }

    return(selected_run)
  }


  observeEvent(input$fileInput_pileup, {
    selected_run <- get_selected_run(values$sample_runs)


    # Check if the selected row has a valid path and is not NA
    if (!is.null(selected_run$path) && length(selected_run$path) > 0 && !is.na(selected_run$path[1])) {
      run_path <- counts_search_dir(selected_run$path[1])  # pair dir for 2n, the run dir otherwise
      # Set up shinyFileChoose with the current run path as the root
      shinyFiles::shinyFileChoose(input, "fileInput_pileup", roots = c(current_run = run_path), session = session)

      # Parse the file path selected by the user
      file_info <- shinyFiles::parseFilePaths(roots = c(current_run = run_path), input$fileInput_pileup)

      # Extract the file path as a character string
      file_path <- as.character(file_info$datapath)

      # Check if file_path is valid and update the reactive value
      if (!is.null(file_path) && length(file_path) > 0 && file_path != "") {
        selected_counts_file(file_path)  # Set the selected file path
        showNotification(paste("Selected counts file is", selected_counts_file()), type = "message")
      }
    } else {
      showNotification("No valid run path found", type = "error")
    }
  })




  observeEvent(input$mount_refit_path, {
    mount_refit_path <- input$mount_refit_path

    # Return immediately if the repository path is empty
    if (mount_refit_path == "") {
      return(NULL)
    }

    # Normalize the mount_refit_path by removing any trailing slash
    normalized_mount_refit_path <- sub("/+$", "", mount_refit_path)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    matched_row <- mount_df[mount_df$normalized_local_path == normalized_mount_refit_path, ]

    if (nrow(matched_row) > 0) {
      updateTextInput(session, "remote_refit_path", value = matched_row$remote_path)
      session_data$remote_refit_path <- matched_row$remote_path
      shinyWidgets::updateSwitchInput(session, "session_remote_refit", value = TRUE)
    } else {
      updateTextInput(session, "remote_refit_path", value = "")
      session_data$remote_refit_path <- ""
      shinyWidgets::updateSwitchInput(session, "session_remote_refit", value = FALSE)
    }
  })


  observeEvent(input$repository_path_impact, {
    repository_path_impact <- input$repository_path_impact

    # Return immediately if the repository path is empty
    if (repository_path_impact == "") {
      return(NULL)
    }

    # Normalize the repository_path_impact by removing any trailing slash
    normalized_repository_path_impact <- sub("/+$", "", repository_path_impact)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)
    print(mount_df)

    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_impact, ]


    if (nrow(matched_row) > 0) {
      updateTextInput(session, "remote_path_impact", value = matched_row$remote_path)
      session_data$remote_path_impact <- matched_row$remote_path
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = TRUE)
      print("No matched rows")
    }
    else
    {
      updateTextInput(session, "remote_path_impact", value = "")
      session_data$remote_path_impact <- ""
      shinyWidgets::updateSwitchInput(session, "session_switch_impact", value = FALSE)
    }
  })

  observeEvent(input$repository_path_tempo, {
    repository_path_tempo <- input$repository_path_tempo

    # Return immediately if the repository path is empty
    if (repository_path_tempo == "") {
      return(NULL)
    }

    # Normalize the repository_path_tempo by removing any trailing slash
    normalized_repository_path_tempo <- sub("/+$", "", repository_path_tempo)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_tempo, ]

    if (nrow(matched_row) > 0) {
      updateTextInput(session, "remote_path_tempo", value = matched_row$remote_path)
      session_data$remote_path_tempo <- matched_row$remote_path
      shinyWidgets::updateSwitchInput(session, "session_switch_tempo", value = TRUE)
    }
    else
    {
      updateTextInput(session, "remote_path_tempo", value = "")
      session_data$remote_path_tempo <- ""
      shinyWidgets::updateSwitchInput(session, "session_switch_tempo", value = FALSE)
    }
  })

  observeEvent(input$repository_path_tcga, {
    repository_path_tcga <- input$repository_path_tcga

    # Return immediately if the repository path is empty
    if (repository_path_tcga == "") {
      return(NULL)
    }

    # Normalize the repository_path_tcga by removing any trailing slash
    normalized_repository_path_tcga <- sub("/+$", "", repository_path_tcga)
    mount_df <- get_mount_info()
    mount_df$normalized_local_path <- sub("/+$", "", mount_df$local_path)

    matched_row <- mount_df[mount_df$normalized_local_path == normalized_repository_path_tcga, ]

    if (nrow(matched_row) > 0) {
      updateTextInput(session, "remote_path_tcga", value = matched_row$remote_path)
      session_data$remote_path_tcga <- matched_row$remote_path
      shinyWidgets::updateSwitchInput(session, "session_switch_tcga", value = TRUE)
    }
    else
    {
      updateTextInput(session, "remote_path_tcga", value = "")
      session_data$remote_path_tcga <- ""
      shinyWidgets::updateSwitchInput(session, "session_switch_tcga", value = FALSE)
    }
  })


  observeEvent(input$button_impactSamplesInput, {

    # Define the regex pattern for valid full input format
    valid_input_pattern_full <- "^[A-Z]-\\d{7}-T\\d{2}-IM\\d{1}_[A-Z]-\\d{7}-N\\d{2}-IM\\d{1}$"
    # Define the regex pattern for valid shortened input format
    valid_input_pattern_short <- "^[A-Z]-\\d{7}-T\\d{2}-IM\\d{1}$"

    # Get the input from the textAreaInput
    impact_samples_input <- input$textAreaInput_impactSamplesInput

    # Split the input string by comma, tab, space, or newline into individual sample IDs
    sample_ids <- unlist(strsplit(impact_samples_input, "[,\t \n]+"))

    # VM: the repository dropdown decides where ids are expanded. Bases already
    # include the all/ bucket root; a 2n repository yields the PAIR dir, which
    # the load step resolves to its default class subtree.
    if (is_vm_mode()) {
      reg   <- get_vm_repositories()
      entry <- reg[reg$label == (input$selectInput_vmRepository %||% ""), , drop = FALSE]
      if (nrow(entry) != 1) {
        showNotification("Choose a repository first.", type = "error", duration = 5)
        return(NULL)
      }
      if (!dir.exists(entry$base)) {
        showNotification(paste0("Repository directory not found: ", entry$base),
                         type = "error", duration = 8)
        return(NULL)
      }
      found <- character()
      tracker <- if (identical(entry$layout, "tempo")) load_wes_tracker() else NULL
      for (sample_id in trimws(sample_ids)) {
        if (!nzchar(sample_id)) next
        r <- resolve_repo_entry_paths(sample_id, entry, tracker)
        if (!is.null(r$error)) {
          showNotification(r$error, type = "error", duration = 5)
          next
        }
        if (length(r$paths) > 1) {
          showNotification(paste0(sample_id, " matches ", length(r$paths), " ", entry$label,
                                  " samples; all were added."), type = "message", duration = 6)
        }
        found <- c(found, r$paths)
      }
      if (length(found) > 0) {
        current_paths <- unlist(strsplit(input$textAreaInput_samplesInput, "[,\t \n]+"))
        all_paths <- unique(c(current_paths, found))
        updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(all_paths, collapse = "\n"))
      }
      return(NULL)
    }

    # Check if remote_path_impact is not empty
    if (nzchar(session_data$remote_path_impact)) {
      combined_values <- list()

      for (sample_id in sample_ids) {

        # Trim leading/trailing whitespace from sample_id
        sample_id <- trimws(sample_id)

        # Skip if sample_id is empty
        if (nzchar(sample_id)) {

          # Check if the sample ID matches either the full or shortened format
          if (grepl(valid_input_pattern_full, sample_id) || grepl(valid_input_pattern_short, sample_id)) {

            # Extract the first 7 characters from the input string
            extracted_part <- substr(sample_id, 1, 7)

            # Build the search path
            search_path <- paste0(session_data$repository_path_impact, "/all/", extracted_part, "/")

            # Check if the sample ID is in the full format
            if (grepl(valid_input_pattern_full, sample_id)) {
              # If it's in full format, use it directly
              combined_value <- paste0(search_path, sample_id)

              # Verify that the folder exists for the full format sample ID
              if (!dir.exists(combined_value)) {
                showNotification(paste("Folder does not exist for:", sample_id), type = "error", duration = 5)
                next  # Skip to the next sample_id
              }

            } else if (grepl(valid_input_pattern_short, sample_id)) {
              # If it's in shortened format, search for matching folders

              matching_folders <- list.dirs(search_path, full.names = FALSE, recursive = FALSE)
              found_folder <- matching_folders[grepl(paste0("^", sample_id), matching_folders)]

              # Check if we found at least one matching folder
              if (length(found_folder) > 0) {
                # Use the first match found
                combined_value <- paste0(search_path, found_folder[1])
              } else {
                showNotification(paste("No matching folder found for:", sample_id), type = "error", duration = 5)
                next  # Skip to the next sample_id
              }
            }

            combined_values <- append(combined_values, combined_value)

          } else {
            showNotification(paste("Invalid format for sample ID:", sample_id), type = "error", duration = 5)
            next  # Skip to the next sample_id
          }
        }
      }

      # Proceed with further processing of combined_values if any valid ones were found
      if (length(combined_values) > 0) {
        current_paths <- unlist(strsplit(input$textAreaInput_samplesInput, "[,\t \n]+"))
        all_paths <- unique(c(current_paths, combined_values))
        updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(all_paths, collapse = "\n"))
      }

    } else {
      showNotification("No repository loaded! Please choose a repository before retrieving samples.", type = "error", duration = 5)
    }
  })


  observeEvent(input$button_tcgaSamplesInput, {

    # Define the regex pattern for valid full input format (long form)
    valid_input_pattern_full_tcga <- "^[A-Z0-9\\-]+_[A-Z0-9\\-]+$"
    # Define the regex pattern for valid shortened input format (short form)
    valid_input_pattern_short_tcga <- "^[A-Z0-9\\-]+$"

    # Get the input from the textAreaInput
    tcga_samples_input <- input$textAreaInput_tcgaSamplesInput

    # Split the input string by comma, tab, space, or newline into individual sample IDs
    sample_ids <- unlist(strsplit(tcga_samples_input, "[,\t \n]+"))

    # Check if remote_path_tcga is not empty
    if (nzchar(session_data$remote_path_tcga)) {

      combined_values <- list()

      # Loop over each sample ID
      for (sample_id in sample_ids) {

        # Trim leading/trailing whitespace from sample_id
        sample_id <- trimws(sample_id)

        # Skip if sample_id is empty
        if (nzchar(sample_id)) {

          # Check if the sample ID matches either the full or shortened format
          if (grepl(valid_input_pattern_full_tcga, sample_id) || grepl(valid_input_pattern_short_tcga, sample_id)) {

            # Extract the first part of the input string (until the second hyphen).
            extracted_part <- sub("^([A-Z0-9]+-[A-Z0-9]+).*", "\\1", sample_id)

            # Build the search path
            search_path <- paste0(session_data$repository_path_tcga, "/all3/", extracted_part, "/")

            # Check if the sample ID is in the full format
            if (grepl(valid_input_pattern_full_tcga, sample_id)) {
              # If it's in full format, use it directly
              combined_value <- paste0(search_path, sample_id)

              # Verify that the folder exists for the full format sample ID
              if (!dir.exists(combined_value)) {
                showNotification(paste("Folder does not exist for:", sample_id), type = "error", duration = 5)
                next  # Skip to the next sample_id
              }

            } else if (grepl(valid_input_pattern_short_tcga, sample_id)) {
              # If it's in shortened format, search for matching folders

              # List the directories in the search_path
              matching_folders <- list.dirs(search_path, full.names = FALSE, recursive = FALSE)

              # Find any folder that starts with the shortened input
              found_folder <- matching_folders[grepl(paste0("^", sample_id), matching_folders)]

              # Check if we found at least one matching folder
              if (length(found_folder) > 0) {
                # Use the first match found
                combined_value <- paste0(search_path, found_folder[1])
              } else {
                showNotification(paste("No matching folder found for:", sample_id), type = "error", duration = 5)
                next  # Skip to the next sample_id
              }
            }

            # Store the combined value in the list
            combined_values <- append(combined_values, combined_value)

          } else {
            showNotification(paste("Invalid format for sample ID:", sample_id), type = "error", duration = 5)
            next  # Skip to the next sample_id
          }
        }
      }

      # Proceed with further processing of combined_values if any valid ones were found
      if (length(combined_values) > 0) {
        current_paths <- unlist(strsplit(input$textAreaInput_samplesInput, "[,\t \n]+"))
        all_paths <- unique(c(current_paths, combined_values))
        updateTextAreaInput(session, "textAreaInput_samplesInput", value = paste(all_paths, collapse = "\n"))
      }

    } else {
      showNotification("No repository loaded! Please choose a repository before retrieving samples.", type = "error", duration = 5)
    }
  })



  library(httr)

  # GitHub base URL for the help files
  base_url <- "https://raw.githubusercontent.com/mskcc/facets-preview/master/www/help_files/"
  api_url <- "https://api.github.com/repos/mskcc/facets-preview/contents/www/help_files"

  # Function to fetch the list of HTML files from the GitHub repository
  get_help_files <- function(api_url) {
    response <- httr::GET(api_url)

    if (httr::status_code(response) == 200) {
      # Parse the JSON response into a structured list
      files_info <- jsonlite::fromJSON(content(response, as = "text", encoding = "UTF-8"))

      # Filter and return only HTML files
      html_files <- files_info$name[grep("\\.html$", files_info$name)]

      return(html_files)
    } else {
      return(NULL)  # Return NULL in case of an error
    }
  }

  # Dynamically generate the list of help files
  help_files <- get_help_files(api_url)

  # Dynamically generate links for each HTML file from GitHub
  output$help_links <- renderUI({
    if (is.null(help_files) || length(help_files) == 0) {
      return(HTML("<p>Error: Could not fetch help files or no HTML files found.</p>"))
    }

    # Create a link for each HTML file
    links <- lapply(help_files, function(file) {
      file_name <- gsub("_", " ", tools::file_path_sans_ext(basename(file)))  # Create readable link text
      tags$li(
        actionLink(inputId = file, label = file_name, style = "cursor: pointer;")
      )
    })

    # Return the unordered list of links with increased font size
    tags$ul(
      style = "font-size: 18px;",  # Increase font size
      do.call(tagList, links)
    )
  })

  # Create an observer for each file link
  observe({
    lapply(help_files, function(file) {
      observeEvent(input[[file]], {
        # Construct the full URL for the file on GitHub
        file_url <- paste0(base_url, file)

        # Try fetching the file from the GitHub URL
        response <- httr::GET(file_url)

        if (httr::status_code(response) == 200) {
          # If the request was successful, get the content and display it
          help_content <- content(response, as = "text", encoding = "UTF-8")

          # Display the HTML content in the help_content UI
          output$help_content <- renderUI({
            HTML(help_content)
          })
        } else {
          # Handle error if the file could not be fetched
          output$help_content <- renderUI({
            HTML("<p>Error: Help file could not be loaded.</p>")
          })
        }
      })
    })
  })


  observeEvent(input$button_refit, {
    if (read_only_block("Refits")) return()
    # Refit parameters, with the wrapper's own defaults as a fallback.
    #
    # These fields are prefilled from the selected run's .out; when that .out
    # carries no min.nhet / snp.nbhd / ndepth the field is left blank, and the
    # numeric gate below used to reject the whole submission with a generic
    # "non-numeric characters" modal. A blank field now falls back to the value
    # the wrapper would have used anyway, and only genuinely non-numeric input is
    # rejected -- naming the offending field.
    refit_param_defaults <- list(
      textInput_newPurityCval    = list(label = "Purity cVal",      default = 100),
      textInput_newHisensCval    = list(label = "Hisens cVal",      default = 50),
      textInput_newPurityMinNHet = list(label = "Purity Min nHet",  default = 15),
      textInput_newHisensMinNHet = list(label = "Hisens Min nHet",  default = 15),
      textInput_newNormalDepth   = list(label = "Normal Depth",     default = 35),
      textInput_newSnpWindowSize = list(label = "SNP Window Size",  default = 250)
    )

    refit_params <- list()
    bad_fields   <- character(0)
    defaulted    <- character(0)
    for (id in names(refit_param_defaults)) {
      spec <- refit_param_defaults[[id]]
      raw  <- trimws(as.character(input[[id]] %||% ""))
      if (!nzchar(raw)) {
        refit_params[[id]] <- spec$default
        defaulted <- c(defaulted, paste0(spec$label, " = ", spec$default))
        next
      }
      val <- suppressWarnings(as.numeric(raw))
      if (is.na(val)) { bad_fields <- c(bad_fields, spec$label); next }
      refit_params[[id]] <- val
    }

    if (length(bad_fields) > 0) {
      showModal(modalDialog(
        title = "Cannot submit refit",
        paste0("These re-fit parameters must be numeric: ",
               paste(bad_fields, collapse = ", "), ".")
      ))
      return(NULL)
    }

    with_dipLogR <- TRUE
    refit_note   <- ""
    dipLogR_raw  <- trimws(as.character(input$textInput_newDipLogR %||% ""))
    if (!nzchar(dipLogR_raw)) {
      # A blank dipLogR is valid and always has been: the flag is simply omitted
      # and facets picks the dipLogR from the purity run.
      with_dipLogR <- FALSE
      refit_note   <- "Refit job is submitted without a dipLogR and therefore will be determined by purity run."
    } else if (is.na(suppressWarnings(as.numeric(dipLogR_raw)))) {
      # Previously this silently emitted "--dipLogR NA".
      showModal(modalDialog(
        title = "Cannot submit refit",
        "dipLogR must be a number, or left blank to let the purity run determine it."
      ))
      return(NULL)
    }

    if (length(defaulted) > 0) {
      showNotification(
        paste0("Using default value(s) for blank re-fit parameter(s): ",
               paste(defaulted, collapse = ", ")),
        type = "warning", duration = 8)
    }

    sample_id <- values$sample_runs$tumor_sample_id[1]

    ## get best fit if exists; otherwise default
    selected_run <- get_selected_run(values$sample_runs)

    # --- Mount/auth logic: skip completely in VM to avoid bad indices ----
    if (!is_vm_mode()) {
      mount_df <- get_mount_info()
      print(selected_run)

      if (nrow(mount_df) > 0) {
        matched_idx <- vapply(
          mount_df$local_path,
          function(local_path) grepl(local_path, selected_run$path[1]),
          logical(1)
        )
        matched_row <- mount_df[matched_idx, , drop = FALSE]

        if (nrow(matched_row) > 0) {
          if (is_restricted_path(matched_row$remote_path)) {
            if (session_data$password_valid == 1 || !is_remote_file(selected_sample_path)) {
              showNotification("Authorized Refit.", type = "message")
            } else {
              showNotification(
                "You are not authorized to perform re-fit on remote sample. Authenticate on the session tab to unlock.",
                type = "error"
              )
              return(NULL)
            }
          }
        }
      }
    }

    # --- Set up parameters for the new refit -------------------------------
    run_path <- selected_run$path[1]

    # Validated (and default-filled) above.
    new_purity_c        <- refit_params$textInput_newPurityCval
    new_hisens_c        <- refit_params$textInput_newHisensCval
    new_purity_m        <- refit_params$textInput_newPurityMinNHet
    new_hisens_m        <- refit_params$textInput_newHisensMinNHet
    new_normal_depth    <- refit_params$textInput_newNormalDepth
    new_snp_window_size <- refit_params$textInput_newSnpWindowSize
    new_facets_lib      <- input$selectInput_newFacetsLib
    new_dipLogR         <- if (with_dipLogR) as.numeric(dipLogR_raw) else NA_real_

    if (!is.null(selected_run$purity_run_cval)) {
      default_run_facets_version <- selected_run$purity_run_version[1]
    } else {
      default_run_facets_version <- selected_run$hisens_run_version[1]
    }

    facets_version_to_use <- new_facets_lib
    if (grepl("use current", new_facets_lib)) {
      facets_version_to_use <- default_run_facets_version
    }

    supported_facets_versions <- values$config$facets_lib %>% data.table
    if (!(facets_version_to_use %in% supported_facets_versions$version)) {
      showModal(modalDialog(
        title  = "Not submitted",
        paste0("Current version of facets-preview does not support refits using facets version: ",
               facets_version_to_use)
      ))
      return(NULL)
    }

    # "Does this parameter differ from the run we are refitting?" -- NA-safe.
    # `new != run_value` returns NA when the run's .out carried no such value,
    # and ifelse(NA, ...) yields NA, which paste0 embedded as the literal "NA"
    # (producing dir names like refit_c50_pc100NANANA).
    differs <- function(new_value, run_value) {
      if (length(run_value) == 0 || is.na(run_value[1])) return(TRUE)
      !identical(as.character(new_value), as.character(run_value[1]))
    }

    name_tag <- paste0(
      "c{new_hisens_c}_pc{new_purity_c}",
      ifelse(with_dipLogR, "_diplogR_{new_dipLogR}", ""),
      ifelse(differs(new_purity_m, selected_run$purity_run_nhet), "_pm{new_purity_m}", ""),
      ifelse(differs(new_hisens_m, selected_run$hisens_run_nhet), "_m{new_hisens_m}", ""),
      ifelse(differs(new_normal_depth, selected_run$purity_run_ndepth), "_nd{new_normal_depth}", ""),
      ifelse(differs(new_snp_window_size, selected_run$purity_run_snp_nbhd), "_n{new_snp_window_size}", ""),
      ifelse(differs(new_facets_lib, selected_run$purity_run_version), "_v{facets_version_to_use}", "")
    )

    name_tag   <- glue(name_tag)
    refit_name <- glue("/refit_{name_tag}")

    cmd_script_pfx <- paste0(run_path, "/refit_jobs/facets_refit_cmd_")
    refit_dir      <- paste0(run_path, refit_name)

    facets_lib_path <- supported_facets_versions[version == facets_version_to_use]$lib_path

    counts_file_name <- selected_counts_file()
    if (is.null(counts_file_name)) {
      set_default_countFile()
      counts_file_name <- selected_counts_file()
    }

    refit_cmd_file <- glue("{cmd_script_pfx}{sample_id}_{name_tag}.sh")

    # Base command: wrapper + lib path + counts + params (same for both modes)
    refit_cmd <- glue(paste0(
      "{values$config$r_script_path}  ",
      "{input$remote_refit_path}lib/facets-suite-2.0.8/run-facets-wrapper.R ",
      "--facets-lib-path {input$remote_refit_path}lib/  ",
      "--counts-file {counts_file_name} ",
      "--sample-id {sample_id} ",
      "--snp-window-size {new_snp_window_size} ",
      "--normal-depth {new_normal_depth} ",
      ifelse(with_dipLogR, "--dipLogR {new_dipLogR} ", ""),
      "--min-nhet {new_hisens_m} ",
      "--purity-min-nhet {new_purity_m} ",
      "--seed 100 ",
      "--cval {new_hisens_c} --purity-cval {new_purity_c} --legacy-output T -e ",
      "--genome hg19 --directory {refit_dir} "
    ))

    # --- Remote branch: VM -> direct Rscript, non-VM -> original LSF/queue ----
    # If the switch is on, submit as a batch job.
    if (input$use_remote_refit_switch) {

      # Validate scheduler resource inputs. These drive the LSF bsub line on the
      # non-VM path only -- the VM path queues a plain script, so a malformed
      # value there used to abort a refit over a field that is never read.
      if (!is_vm_mode()) {
        if (!grepl("^\\d{1,2}:\\d{2}$", input$textInput_timeLimit)) {
          showNotification("Time Limit must be in the format H:MM.", type = "error")
          return(NULL)
        }

        if (!grepl("^\\d+$", input$textInput_cores)) {
          showNotification("Num. Cores must be an integer.", type = "error")
          return(NULL)
        }

        if (!grepl("^\\d+$", input$textInput_memory)) {
          showNotification("Memory must be an integer.", type = "error")
          return(NULL)
        }
      }

      if (is_vm_mode()) {
        ## VM mode: drop a .sh into the refit queue, which the refit_manager
        ## Nextflow listener picks up and runs. Paths come from the FP_IRIS_*
        ## environment (set by facetflow); the literals below are the values that
        ## were hardcoded here, kept as fallbacks so an unset environment
        ## produces exactly the command it always did.
        iris_rscript <- Sys.getenv(
          "FP_IRIS_RSCRIPT",
          "/admin/software/spack/0.23/spack/opt/spack/linux-rhel8-icelake/gcc-12.2.0/r-3.6.3-x2oll3y4cue6hqe7iijy5l72xycngdxo/bin/Rscript")
        iris_wrapper <- Sys.getenv("FP_IRIS_WRAPPER",
                                   "/data1/core005/facetflow/facets-suite/run-facets-wrapper.R")
        iris_rlibs   <- Sys.getenv("FP_IRIS_RLIBS", "/data1/core005/facetflow/Rlib")
        iris_queue   <- Sys.getenv("FP_IRIS_REFIT_QUEUE", "/data1/core005/facetflow/fp/queue/")

        base_refit_name <- basename(refit_cmd_file)

        if (isTRUE(values$is_2n)) {
          ## 2n refits are a SEPARATE path: a different wrapper (facets-suite-2n),
          ## reference normal pools, a pair-level counts file, and a split step
          ## afterwards. Nothing here touches the standard command above.
          refit_2n <- build_refit_cmd_2n(
            sample_id      = sample_id,
            pair_dir       = dirname(sub('/+$', '', run_path)),
            fit_class      = values$fit_class,
            refit_tag      = name_tag,
            with_dipLogR   = with_dipLogR,
            new_dipLogR    = new_dipLogR,
            min_nhet       = new_hisens_m,
            purity_min_nhet= new_purity_m,
            snp_window     = new_snp_window_size,
            normal_depth   = new_normal_depth,
            counts_file    = counts_file_name,
            purity_cval    = new_purity_c,
            hisens_cval    = new_hisens_c)

          if (!is.null(refit_2n$error)) {
            showModal(modalDialog(title = "Cannot submit 2n refit", refit_2n$error))
            return(NULL)
          }

          refit_cmd       <- refit_2n$script
          refit_dir       <- refit_2n$refit_dirs
          base_refit_name <- sub('\\.sh$', '_2n.sh', base_refit_name)
          refit_note      <- paste(c(refit_note, refit_2n$note), collapse = " ")
        } else {
          refit_cmd <- glue(paste0(
            '{iris_rscript} ',
            '{iris_wrapper} ',
            '--facets-lib-path {iris_rlibs} ',
            '--counts-file {counts_file_name} ',
            '--sample-id {sample_id} ',
            '--snp-window-size {new_snp_window_size} ',
            '--normal-depth {new_normal_depth} ',
            ifelse(with_dipLogR, '--dipLogR {new_dipLogR} ', ''),
            '--min-nhet {new_hisens_m} ',
            '--purity-min-nhet {new_purity_m} ',
            '--seed 100 ',
            '--cval {new_hisens_c} --purity-cval {new_purity_c} --legacy-output T -e ',
            '--genome hg19 --directory {refit_dir} '
          ))
        }

        queue_file_path <- file.path(sub('/+$', '', iris_queue),
                                     paste0('refit_', base_refit_name))

        if (!queue_refit_job(queue_file_path, refit_cmd)) return(NULL)

        # refit_cmd now represents the actual command for logging/printing later

      } else {
        ## Non-VM: legacy LSF path via queue file (unchanged)

        counts_file_name <- selected_counts_file()
        if (is.null(counts_file_name)) {
          set_default_countFile()
          counts_file_name <- selected_counts_file()
        }

        refit_dir <- paste0(run_path, refit_name)

        # Build our command for submitting to bsub on the remote host
        counts_file_name <- get_remote_path(counts_file_name)
        refit_dir_remote <- get_remote_path(refit_dir)

        refit_cmd <- glue(paste0(
          '/opt/common/CentOS_7/R/R-3.6.3/bin/Rscript  ',
          '{input$remote_refit_path}lib/facets-suite-2.0.8/run-facets-wrapper.R ',
          '--facets-lib-path {input$remote_refit_path}lib/  ',
          '--counts-file {counts_file_name} ',
          '--sample-id {sample_id} ',
          '--snp-window-size {new_snp_window_size} ',
          '--normal-depth {new_normal_depth} ',
          ifelse(with_dipLogR, '--dipLogR {new_dipLogR} ', ''),
          '--min-nhet {new_hisens_m} ',
          '--purity-min-nhet {new_purity_m} ',
          '--seed 100 ',
          '--cval {new_hisens_c} --purity-cval {new_purity_c} --legacy-output T -e ',
          '--genome hg19 --directory {refit_dir_remote} '
        ))

        base_refit_name <- basename(refit_cmd_file)

        lsf_cmd <- glue(
          'bsub -J "refit_{base_refit_name}" ',
          '-R "rusage[mem={input$textInput_memory}G]" ',
          '-We {input$textInput_timeLimit} ',
          '-n {input$textInput_cores} ',
          '-o {input$remote_refit_path}log/{base_refit_name}_bsub.out ',
          '-e {input$remote_refit_path}log/{base_refit_name}_bsub.err ',
          '{refit_cmd}'
        )

        # Write the command to our listener queue directory.
        refit_cmd <- lsf_cmd
        output_file_path <- glue('{input$mount_refit_path}queue/refit_{base_refit_name}')
        if (!queue_refit_job(output_file_path, refit_cmd)) return(NULL)
      }
    }



    print(refit_cmd)

    showModal(modalDialog(
      title = "Job submitted!",
      paste0(
        ifelse(refit_note != "", paste("Warning: ", refit_note, "\n\n"), ""),
        "Check back in a few minutes. Logs: ", refit_cmd_file, ".*"
      )
    ))
    values$submitted_refit <- c(values$submitted_refit, refit_dir)

    # Local execution ONLY in non-VM mode when NOT using remote refit
    if (!is_vm_mode() && !input$use_remote_refit_switch) {
      system(refit_cmd, intern = TRUE)
    }

    selected_counts_file()
  })



}
