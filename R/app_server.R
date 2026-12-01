#' Dashboard BuildR server
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#'
#' @return No return value.
#' @keywords internal
app_server <- function(
    input,
    output,
    session
) {
    
  # Select a folder to open dashboard ####
  
  volumes <- c(
    Home = fs::path_home()
  )
  
  shinyDirChoose(
    input,
    id = "folder",
    roots = volumes,
    session = session
  )
  
  #
  # If Dashboard BuildR was launched from an R project
  # that looks like a dashboard-template project, use
  # that project automatically.
  #
  startup_folder <- detect_dashboard_project_root(
    getwd()
  )
  
  selected_folder <- reactiveVal(
    startup_folder
  )
  
  #
  # Manual folder selection takes precedence whenever
  # the user uses the Browse button.
  #
  observeEvent(
    input$folder,
    {
      
      selected_path <- parseDirPath(
        roots = volumes,
        selection = input$folder
      )
      
      if (length(selected_path) == 0) {
        return()
      }
      
      selected_folder(
        normalizePath(
          selected_path[[1]],
          winslash = "/",
          mustWork = TRUE
        )
      )
    },
    ignoreInit = TRUE
  )
  
  folder <- reactive({
    
    selected_path <- selected_folder()
    
    req(
      !is.null(selected_path),
      length(selected_path) == 1,
      nzchar(selected_path)
    )
    
    selected_path
  })
  
  github_origin <- reactive({
    req(folder())
    
    result <- tryCatch(
      system2(
        command = "git",
        args = c(
          "-C",
          shQuote(folder()),
          "remote",
          "get-url",
          "origin"
        ),
        stdout = TRUE,
        stderr = TRUE
      ),
      error = function(error) {
        character()
      }
    )
    
    status <- attr(result, "status")
    
    if (
      length(result) == 0 ||
      (!is.null(status) && status != 0)
    ) {
      return(NULL)
    }
    
    remote_url <- trimws(result[1])
    
    if (!nzchar(remote_url)) {
      return(NULL)
    }
    
    # Convert GitHub SSH remotes:
    # git@github.com:organisation/repository.git
    # into:
    # https://github.com/organisation/repository
    if (grepl("^git@github\\.com:", remote_url)) {
      remote_url <- sub(
        "^git@github\\.com:",
        "https://github.com/",
        remote_url
      )
    }
    
    # Convert ssh://git@github.com/organisation/repository.git
    if (grepl("^ssh://git@github\\.com/", remote_url)) {
      remote_url <- sub(
        "^ssh://git@github\\.com/",
        "https://github.com/",
        remote_url
      )
    }
    
    remote_url <- sub(
      "\\.git$",
      "",
      remote_url
    )
    
    remote_url
  })
  
  output$github_origin <- renderUI({
    origin <- github_origin()
    
    tags$div(
      style = "margin-top: 12px; margin-bottom: 12px;",
      
      tags$strong("GitHub repository"),
      
      tags$br(),
      
      if (is.null(origin)) {
        tags$em(
          "No Git origin was found."
        )
      } else if (grepl("^https?://github\\.com/", origin)) {
        tags$a(
          href = origin,
          target = "_blank",
          rel = "noopener noreferrer",
          sub("^https?://", "", origin)
        )
      } else {
        tags$span(origin)
      }
    )
  })
  
  output$path <- renderText({
    folder()
  })

  # Open dashboard preview in new tab ####
  observeEvent(
    input$`launch-dashboard`,
    {
      req(folder())
      
      live_server_url <- "http://127.0.0.1:5500/"
      
      live_server_response <- try(
        httr2::request(
          live_server_url
        ) |>
          httr2::req_timeout(1) |>
          httr2::req_perform(),
        silent = TRUE
      )
      
      if (
        !inherits(
          live_server_response,
          "try-error"
        )
      ) {
        
        browseURL(
          live_server_url
        )
        
        return()
      }
      
      port <- 4321
      
      servr::daemon_stop()
      
      servr::httd(
        dir = folder(),
        port = port,
        daemon = TRUE,
        browse = FALSE
      )
      
      browseURL(
        sprintf(
          "http://127.0.0.1:%d",
          port
        )
      )
    }
  )
  
  # Loaded tables ####
  # Loaded data tables ####
  
  loaded_tables_version <- reactiveVal(0)
  
  selected_loaded_table <- reactiveVal(NULL)
  
  pending_custom_import <- reactiveVal(
    NULL
  )
  
  custom_category_orders <- reactiveVal(
    list()
  )
  
  custom_table_pending_delete <- reactiveVal(NULL)
  
  loaded_table_files <- reactive({
    req(folder())
    
    # Allows this list to be refreshed after data.R runs.
    loaded_tables_version()
    
    data_directory <- file.path(
      folder(),
      "public",
      "data"
    )
    
    if (!dir.exists(data_directory)) {
      return(character())
    }
    
    files <- list.files(
      path = data_directory,
      pattern = "\\.csv$",
      full.names = TRUE,
      ignore.case = TRUE
    )
    
    sort(files)
  })
  
  
  loaded_table_metadata <- reactive({
    req(folder())
    
    loaded_tables_version()
    
    metadata_path <- file.path(
      folder(),
      "public",
      "data",
      "data.json"
    )
    
    if (!file.exists(metadata_path)) {
      return(list())
    }
    
    # Treat an empty file as "no metadata yet".
    if (file.info(metadata_path)$size == 0) {
      return(list())
    }
    
    metadata_text <- paste(
      readLines(
        metadata_path,
        warn = FALSE,
        encoding = "UTF-8"
      ),
      collapse = "\n"
    )
    
    # Ignore files containing only whitespace.
    if (!nzchar(trimws(metadata_text))) {
      return(list())
    }
    
    tryCatch(
      jsonlite::fromJSON(
        txt = metadata_text,
        simplifyVector = FALSE
      ),
      error = function(error) {
        
        showNotification(
          paste(
            "Could not read public/data/data.json:",
            error$message
          ),
          type = "error",
          duration = NULL
        )
        
        list()
      }
    )
  })
  
  
  output$loaded_tables_ui <- renderUI({
    
    files <- loaded_table_files()
    metadata <- loaded_table_metadata()
    
    tagList(
      h4("Tables loaded"),
      
      if (length(files) == 0) {
        
        tags$em(
          "No tables have been loaded yet."
        )
        
      } else {
        
        tags$div(
          class = "loaded-tables-list",
          
          lapply(files, function(file_path) {
            
            matrix <- tools::file_path_sans_ext(
              basename(file_path)
            )
            
            table_metadata <- metadata[[matrix]]
            
            table_label <- if (
              !is.null(table_metadata) &&
              !is.null(table_metadata$label) &&
              length(table_metadata$label) > 0 &&
              nzchar(as.character(table_metadata$label)[1])
            ) {
              as.character(table_metadata$label)[1]
            } else {
              matrix
            }
            
            display_name <- paste0(
              table_label,
              " (",
              matrix,
              ")"
            )
            
            tags$div(
              style = paste(
                "display: flex;",
                "align-items: center;",
                "justify-content: space-between;",
                "gap: 10px;",
                "margin-bottom: 8px;"
              ),
              
              tags$span(
                display_name,
                title = display_name,
                style = paste(
                  "overflow-wrap: anywhere;",
                  "line-height: 1.25;",
                  "flex: 1;",
                  "min-width: 0;"
                )
              ),
              
              tags$button(
                type = "button",
                class = "btn btn-default btn-sm",
                title = paste0(
                  "View ",
                  matrix
                ),
                style = "flex-shrink: 0;",
                
                onclick = sprintf(
                  paste0(
                    "Shiny.setInputValue(",
                    "'view_loaded_table', ",
                    "{matrix: %s, nonce: Math.random()}, ",
                    "{priority: 'event'}",
                    ");"
                  ),
                  jsonlite::toJSON(
                    matrix,
                    auto_unbox = TRUE
                  )
                ),
                
                icon("eye"),
                " View"
              )
            )
          })
        )
      }
    )
  })
  
  
  observeEvent(input$view_loaded_table, {
    req(input$view_loaded_table$matrix)
    
    matrix <- as.character(
      input$view_loaded_table$matrix
    )
    
    available_matrices <- tools::file_path_sans_ext(
      basename(loaded_table_files())
    )
    
    if (!matrix %in% available_matrices) {
      showNotification(
        "The selected table could not be found.",
        type = "error"
      )
      
      return()
    }
    
    selected_loaded_table(matrix)
    
    metadata <- loaded_table_metadata()
    table_metadata <- metadata[[matrix]]
    
    table_label <- if (
      !is.null(table_metadata) &&
      !is.null(table_metadata$label) &&
      length(table_metadata$label) > 0 &&
      nzchar(as.character(table_metadata$label)[1])
    ) {
      as.character(table_metadata$label)[1]
    } else {
      "Data table"
    }
    
    modal_title <- paste0(
      matrix,
      " - ",
      table_label
    )
    
    showModal(
      modalDialog(
        title = modal_title,
        
        tags$div(
          style = paste(
            "width: 100%;",
            "overflow: hidden;"
          ),
          
          DT::DTOutput("loaded_table_view")
        ),
        
        tags$div(
          style = paste(
            "margin-top: 12px;",
            "font-size: 0.9em;"
          ),
          
          uiOutput("loaded_table_updated")
        ),
        
        footer = modalButton("Close"),
        
        size = "l",
        easyClose = TRUE
      )
    )
  })
  
  
  output$loaded_table_view <- DT::renderDT({
    matrix <- selected_loaded_table()
    
    req(matrix)
    req(folder())
    
    csv_path <- file.path(
      folder(),
      "public",
      "data",
      paste0(matrix, ".csv")
    )
    
    validate(
      need(
        file.exists(csv_path),
        paste0(
          "The CSV file could not be found: ",
          basename(csv_path)
        )
      )
    )
    
    table_data <- read.csv(
      csv_path,
      check.names = FALSE,
      stringsAsFactors = FALSE,
      encoding = "UTF-8"
    )
    
    DT::datatable(
      table_data,
      rownames = FALSE,
      selection = "none",
      filter = "none",
      class = "cell-border compact stripe",
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = TRUE,
        info = FALSE,
        scrollX = TRUE,
        scrollY = "60vh",
        scrollCollapse = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  
  output$loaded_table_updated <- renderUI({
    matrix <- selected_loaded_table()
    
    req(matrix)
    
    metadata <- loaded_table_metadata()
    table_metadata <- metadata[[matrix]]
    
    updated_value <- if (
      !is.null(table_metadata) &&
      !is.null(table_metadata$updated) &&
      length(table_metadata$updated) > 0
    ) {
      as.character(table_metadata$updated)[1]
    } else {
      NA_character_
    }
    
    updated_date <- suppressWarnings(
      as.Date(updated_value)
    )
    
    if (is.na(updated_date)) {
      tags$span(
        tags$strong("Updated: "),
        "Date unavailable"
      )
    } else {
      tags$span(
        tags$strong("Updated: "),
        format(
          updated_date,
          "%d/%m/%Y"
        )
      )
    }
  })
  
  # Dashboard settings tab ####
  
  ## Read in config file ####
  config_version <- reactiveVal(0)
  
  config_file <- reactive({
    
    selected_path <- folder()
    
    req(
      !is.null(selected_path),
      nzchar(selected_path)
    )
    
    # Re-read the file after it has been updated
    config_version()
    
    config_path <- file.path(
      selected_path,
      "src",
      "config",
      "config.js"
    )
    
    validate(
      need(
        file.exists(config_path),
        "No config.js file was found."
      )
    )
    
    config_text <- readLines(
      config_path,
      warn = FALSE
    ) |>
      paste(
        collapse = "\n"
      )
    
    config_text <- sub(
      pattern = "^\\s*export\\s+const\\s+config\\s*=",
      replacement = "var config =",
      x = config_text
    )
    
    ctx <- V8::v8()
    ctx$eval(config_text)
    
    ctx$get("config")
  })
  
  ## Output config information in app
  config_table <- reactive({
    config <- config_file()
    
    format_value <- function(value) {
      
      if (is.null(value)) {
        return("")
      }
      
      if (is.data.frame(value)) {
        rows <- apply(value, 1, function(row) {
          paste(
            paste(names(row), row, sep = ": "),
            collapse = ", "
          )
        })
        
        return(paste(rows, collapse = "<br>"))
      }
      
      if (is.list(value)) {
        entries <- vapply(
          value,
          function(item) {
            
            if (is.null(item)) {
              return("")
            }
            
            if (is.data.frame(item)) {
              rows <- apply(item, 1, function(row) {
                paste(
                  paste(names(row), row, sep = ": "),
                  collapse = ", "
                )
              })
              
              return(paste(rows, collapse = "<br>"))
            }
            
            if (is.list(item)) {
              return(
                paste(
                  paste(
                    names(item),
                    unlist(item, use.names = FALSE),
                    sep = ": "
                  ),
                  collapse = ", "
                )
              )
            }
            
            paste(item, collapse = ", ")
          },
          character(1)
        )
        
        return(paste(entries, collapse = "<br>"))
      }
      
      if (length(value) > 1) {
        return(paste(value, collapse = "<br>"))
      }
      
      as.character(value)
    }
    
    setting_names <- c(
      "Dashboard Title",
      "Pages",
      "Portal",
      "Department",
      "Import data",
      "RateIt link"
    )
    
    display_config_names <- names(config)[
      names(config) != "custom"
    ]
    
    content <- vapply(
      display_config_names,
      function(config_name) {
        
        value <- config[[config_name]]
        
        if (config_name == "navigation") {
          
          default_hrefs <- c(
            "index.html",
            "page.html",
            "user-notes.html"
          )
          
          pages <- value |>
            dplyr::filter(!.data$href %in% default_hrefs)
          
          if (nrow(pages) == 0) {
            return(
              paste0(
                "<em>",
                "No pages yet click Edit to start adding dashboard pages",
                "</em>"
              )
            )
          }
          
          return(
            paste(
              pages$text,
              collapse = "<br>"
            )
          )
        }
        
        if (config_name == "matrix") {
          
          matrices <- value
          
          matrices <- matrices[
            !matrices %in% c(
              "EXAMPLETABLE1",
              "EXAMPLETABLE2"
            )
          ]
          
          custom_tables <- if (
            !is.null(config$custom)
          ) {
            as.character(
              unlist(
                config$custom,
                use.names = FALSE
              )
            )
          } else {
            character()
          }
          
          custom_tables <- trimws(
            custom_tables
          )
          
          custom_tables <- custom_tables[
            nzchar(custom_tables)
          ]
          
          portal_text <- if (
            length(matrices) > 0
          ) {
            paste(
              matrices,
              collapse = "<br>"
            )
          } else {
            "<em>No Data Portal tables yet.</em>"
          }
          
          custom_text <- if (
            length(custom_tables) > 0
          ) {
            paste0(
              "<br><br><strong>Custom CSV tables</strong><br>",
              paste(
                custom_tables,
                collapse = "<br>"
              )
            )
          } else {
            ""
          }
          
          return(
            paste0(
              portal_text,
              custom_text
            )
          )
        }
        
        if (config_name == "custom") {
          
          custom_tables <- value
          
          if (
            is.null(custom_tables) ||
            length(custom_tables) == 0
          ) {
            return(
              paste0(
                "<em>",
                "No custom CSV tables yet.",
                "</em>"
              )
            )
          }
          
          custom_tables <- as.character(
            unlist(
              custom_tables,
              use.names = FALSE
            )
          )
          
          custom_tables <- trimws(
            custom_tables
          )
          
          custom_tables <- custom_tables[
            nzchar(custom_tables)
          ]
          
          if (length(custom_tables) == 0) {
            return(
              paste0(
                "<em>",
                "No custom CSV tables yet.",
                "</em>"
              )
            )
          }
          
          return(
            paste(
              custom_tables,
              collapse = "<br>"
            )
          )
        }
        
        format_value(value)
      },
      character(1)
    )
    
    result <- data.frame(
      Setting = setting_names,
      Content = content,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    result$Edit <- vapply(
      seq_len(nrow(result)),
      function(i) {
        sprintf(
          paste0(
            '<button class="btn btn-primary btn-sm" ',
            'onclick="Shiny.setInputValue(\'edit_setting\', %d, ',
            '{priority: \'event\'})">Edit</button>'
          ),
          i
        )
      },
      character(1)
    )
    
    result
  })
  
  output$config_table <- DT::renderDataTable({
    DT::datatable(
      config_table(),
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE
      )
    )
  })
  
  ## Edit the dashboard title ####
  ### Editing panel ####
  observeEvent(input$edit_setting, {
    req(input$edit_setting)
    
    # Only handle the first row for now
    req(input$edit_setting == 1)
    
    config <- config_file()
    
    showModal(
      modalDialog(
        title = "Edit dashboard title",
        
        textInput(
          inputId = "new_dashboard_title",
          label = "Dashboard title",
          value = config$title,
          width = "100%"
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            inputId = "save_dashboard_title",
            label = "Save",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  ### Saving changes to title ####
  observeEvent(input$save_dashboard_title, {
    req(folder())
    req(input$new_dashboard_title)
    
    new_title <- trimws(input$new_dashboard_title)
    
    validate(
      need(nzchar(new_title), "The dashboard title cannot be empty.")
    )
    
    config_path <- file.path(
      folder(),
      "src",
      "config",
      "config.js"
    )
    
    validate(
      need(file.exists(config_path), "No config.js file was found.")
    )
    
    config_lines <- readLines(
      config_path,
      warn = FALSE,
      encoding = "UTF-8"
    )
    
    title_line <- grep(
      '^\\s*["\']title["\']\\s*:',
      config_lines
    )
    
    validate(
      need(
        length(title_line) == 1,
        'Could not uniquely identify the "title" property.'
      )
    )
    
    # Escape characters that have a special meaning in JavaScript strings
    escaped_title <- new_title |>
      gsub("\\\\", "\\\\\\\\", x = _) |>
      gsub('"', '\\\\"', x = _) |>
      gsub("\r", "\\\\r", x = _) |>
      gsub("\n", "\\\\n", x = _)
    
    existing_indent <- sub(
      '^(\\s*).*',
      '\\1',
      config_lines[title_line]
    )
    
    has_comma <- grepl(
      ',\\s*$',
      config_lines[title_line]
    )
    
    config_lines[title_line] <- paste0(
      existing_indent,
      '"title": "',
      escaped_title,
      '"',
      if (has_comma) "," else ""
    )
    
    writeLines(
      config_lines,
      config_path,
      useBytes = TRUE
    )
    
    # Force config_file() and the table to re-read config.js
    config_version(config_version() + 1)
    
    removeModal()
    
    showNotification(
      "Dashboard title updated.",
      type = "message"
    )
  })
  
  ## Edit the RateIt link ####
  observeEvent(input$edit_setting, {
    req(input$edit_setting == 6)
    
    config <- config_file()
    
    showModal(
      modalDialog(
        title = "Update RateIt link",
        
        textInput(
          inputId = "new_rateit_link",
          label = "RateIt link",
          value = config$rateit,
          width = "100%"
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            inputId = "save_rateit_link",
            label = "Save",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  observeEvent(input$save_rateit_link, {
    req(folder())
    
    new_rateit_link <- trimws(input$new_rateit_link)
    
    if (!nzchar(new_rateit_link)) {
      showNotification(
        "The RateIt link cannot be empty.",
        type = "error"
      )
      return()
    }
    
    config_path <- file.path(
      folder(),
      "src",
      "config",
      "config.js"
    )
    
    if (!file.exists(config_path)) {
      showNotification(
        "No config.js file was found.",
        type = "error"
      )
      return()
    }
    
    config_lines <- readLines(
      config_path,
      warn = FALSE,
      encoding = "UTF-8"
    )
    
    rateit_line <- grep(
      '^\\s*["\']rateit["\']\\s*:',
      config_lines
    )
    
    if (length(rateit_line) != 1) {
      showNotification(
        'Could not uniquely identify the "rateit" property.',
        type = "error",
        duration = NULL
      )
      return()
    }
    
    escaped_link <- new_rateit_link |>
      gsub("\\\\", "\\\\\\\\", x = _) |>
      gsub('"', '\\\\"', x = _) |>
      gsub("\r", "\\\\r", x = _) |>
      gsub("\n", "\\\\n", x = _)
    
    existing_indent <- sub(
      '^(\\s*).*',
      '\\1',
      config_lines[rateit_line]
    )
    
    has_comma <- grepl(
      ',\\s*$',
      config_lines[rateit_line]
    )
    
    config_lines[rateit_line] <- paste0(
      existing_indent,
      '"rateit": "',
      escaped_link,
      '"',
      if (has_comma) "," else ""
    )
    
    writeLines(
      config_lines,
      config_path,
      useBytes = TRUE
    )
    
    config_version(
      config_version() + 1
    )
    
    removeModal()
    
    showNotification(
      "RateIt link updated.",
      type = "message"
    )
  })
  
  ### Create, rename, delete and reorder pages ####
  #### Draft object of changes to pages ####
  pages_draft <- reactiveVal(
    data.frame(
      href = character(),
      text = character(),
      original_href = character(),
      stringsAsFactors = FALSE
    )
  )
  
  editing_page_row <- reactiveVal(NULL)
  
  initialise_pages_draft <- function() {
    
    navigation <- config_file()$navigation
    
    default_hrefs <- c(
      "index.html",
      "page.html",
      "user-notes.html"
    )
    
    pages <- navigation[
      !navigation$href %in% default_hrefs,
      c("href", "text"),
      drop = FALSE
    ]
    
    pages$original_href <- pages$href
    
    pages_draft(pages)
  }
  
  #### Display pages edit screen ####
  show_pages_modal <- function() {
    
    showModal(
      modalDialog(
        title = "Edit dashboard pages",
        
        actionButton(
          "add_page",
          label = NULL,
          icon = icon("plus"),
          class = "btn-success",
          title = "Add page"
        ),
        
        tags$div(
          style = "margin-top: 15px;",
          DT::DTOutput("pages_editor_table")
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            "save_pages",
            "Save",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  observeEvent(input$edit_setting, {
    
    req(input$edit_setting == 2)
    
    initialise_pages_draft()
    show_pages_modal()
  })
  
  output$pages_editor_table <- DT::renderDT({
    
    pages <- pages_draft()
    
    if (nrow(pages) == 0) {
      
      display <- data.frame(
        Page = paste0(
          "<em>",
          "No pages yet. Click + to start adding dashboard pages.",
          "</em>"
        ),
        Actions = "",
        stringsAsFactors = FALSE
      )
      
    } else {
      
      display <- data.frame(
        Page = pages$text,
        Actions = vapply(
          seq_len(nrow(pages)),
          function(i) {
            
            up_disabled <- if (i == 1) {
              "disabled"
            } else {
              ""
            }
            
            down_disabled <- if (i == nrow(pages)) {
              "disabled"
            } else {
              ""
            }
            
            sprintf(
              paste0(
                '<div class="btn-group" role="group">',
                
                '<button class="btn btn-default btn-sm" %s ',
                'title="Move up" ',
                'onclick="Shiny.setInputValue(',
                '\'page_action\', ',
                '{action:\'up\', row:%d, nonce:Math.random()}, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-arrow-up"></i>',
                '</button>',
                
                '<button class="btn btn-default btn-sm" %s ',
                'title="Move down" ',
                'onclick="Shiny.setInputValue(',
                '\'page_action\', ',
                '{action:\'down\', row:%d, nonce:Math.random()}, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-arrow-down"></i>',
                '</button>',
                
                '<button class="btn btn-primary btn-sm" ',
                'title="Rename" ',
                'onclick="Shiny.setInputValue(',
                '\'page_action\', ',
                '{action:\'rename\', row:%d, nonce:Math.random()}, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-pencil"></i>',
                '</button>',
                
                '<button class="btn btn-danger btn-sm" ',
                'title="Delete" ',
                'onclick="Shiny.setInputValue(',
                '\'page_action\', ',
                '{action:\'delete\', row:%d, nonce:Math.random()}, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-trash"></i>',
                '</button>',
                
                '</div>'
              ),
              up_disabled,
              i,
              down_disabled,
              i,
              i,
              i
            )
          },
          character(1)
        ),
        stringsAsFactors = FALSE
      )
    }
    
    DT::datatable(
      display,
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        columnDefs = list(
          list(
            targets = 1,
            className = "dt-center",
            width = "180px"
          )
        )
      )
    )
  })
  
  observeEvent(input$add_page, {
    
    showModal(
      modalDialog(
        title = "Add dashboard page",
        
        textInput(
          "new_page_name",
          "Page name",
          value = ""
        ),
        
        tags$small(
          "The file name will be generated automatically."
        ),
        
        footer = tagList(
          actionButton(
            "cancel_add_page",
            "Cancel"
          ),
          actionButton(
            "confirm_add_page",
            "Add",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  observeEvent(input$cancel_add_page, {
    show_pages_modal()
  })
  
  observeEvent(input$confirm_add_page, {
    
    page_name <- trimws(input$new_page_name)
    
    if (!nzchar(page_name)) {
      showNotification(
        "Enter a page name.",
        type = "error"
      )
      return()
    }
    
    new_href <- tryCatch(
      slugify_page(page_name),
      error = function(error) {
        showNotification(
          error$message,
          type = "error"
        )
        NULL
      }
    )
    
    req(new_href)
    
    reserved_hrefs <- c(
      "index.html",
      "page.html",
      "user-notes.html"
    )
    
    if (new_href %in% reserved_hrefs) {
      showNotification(
        "That page name creates a reserved file name.",
        type = "error"
      )
      return()
    }
    
    pages <- pages_draft()
    
    if (new_href %in% pages$href) {
      showNotification(
        "A page with that file name already exists.",
        type = "error"
      )
      return()
    }
    
    pages <- rbind(
      pages,
      data.frame(
        href = new_href,
        text = page_name,
        original_href = NA_character_,
        stringsAsFactors = FALSE
      )
    )
    
    pages_draft(pages)
    show_pages_modal()
  })
  
  observeEvent(input$page_action, {
    
    action <- input$page_action$action
    row <- as.integer(input$page_action$row)
    
    pages <- pages_draft()
    
    req(
      row >= 1,
      row <= nrow(pages)
    )
    
    if (action == "up" && row > 1) {
      
      order <- seq_len(nrow(pages))
      order[c(row - 1, row)] <- order[c(row, row - 1)]
      
      pages_draft(pages[order, , drop = FALSE])
    }
    
    if (action == "down" && row < nrow(pages)) {
      
      order <- seq_len(nrow(pages))
      order[c(row, row + 1)] <- order[c(row + 1, row)]
      
      pages_draft(pages[order, , drop = FALSE])
    }
    
    if (action == "delete") {
      
      pages <- pages[-row, , drop = FALSE]
      rownames(pages) <- NULL
      
      pages_draft(pages)
    }
    
    if (action == "rename") {
      
      editing_page_row(row)
      
      showModal(
        modalDialog(
          title = "Rename dashboard page",
          
          textInput(
            "renamed_page_name",
            "Page name",
            value = pages$text[row]
          ),
          
          footer = tagList(
            actionButton(
              "cancel_rename_page",
              "Cancel"
            ),
            actionButton(
              "confirm_rename_page",
              "Rename",
              class = "btn-primary"
            )
          ),
          
          easyClose = FALSE
        )
      )
    }
  })
  
  observeEvent(input$cancel_rename_page, {
    editing_page_row(NULL)
    show_pages_modal()
  })
  
  observeEvent(input$confirm_rename_page, {
    
    row <- editing_page_row()
    req(row)
    
    page_name <- trimws(input$renamed_page_name)
    
    if (!nzchar(page_name)) {
      showNotification(
        "Enter a page name.",
        type = "error"
      )
      return()
    }
    
    new_href <- tryCatch(
      slugify_page(page_name),
      error = function(error) {
        showNotification(
          error$message,
          type = "error"
        )
        NULL
      }
    )
    
    req(new_href)
    
    reserved_hrefs <- c(
      "index.html",
      "page.html",
      "user-notes.html"
    )
    
    if (new_href %in% reserved_hrefs) {
      showNotification(
        "That page name creates a reserved file name.",
        type = "error"
      )
      return()
    }
    
    pages <- pages_draft()
    
    duplicate <- pages$href == new_href
    duplicate[row] <- FALSE
    
    if (any(duplicate)) {
      showNotification(
        "A page with that file name already exists.",
        type = "error"
      )
      return()
    }
    
    pages$text[row] <- page_name
    pages$href[row] <- new_href
    
    pages_draft(pages)
    editing_page_row(NULL)
    
    show_pages_modal()
  })
  
  observeEvent(input$save_pages, {
    
    project_root <- folder()
    src_directory <- file.path(project_root, "src")
    config_path <- file.path(
      project_root,
      "src",
      "config",
      "config.js"
    )
    
    pages <- pages_draft()
    
    current_navigation <- config_file()$navigation
    
    old_pages <- current_navigation[
      !current_navigation$href %in% c(
        "index.html",
        "page.html",
        "user-notes.html"
      ),
      c("href", "text"),
      drop = FALSE
    ]
    
    tryCatch({
      
      # Check generated destination paths before changing anything.
      for (i in seq_len(nrow(pages))) {
        
        original_href <- pages$original_href[i]
        new_href <- pages$href[i]
        
        is_new <- is.na(original_href)
        is_renamed <- !is_new && original_href != new_href
        
        if (is_new || is_renamed) {
          
          destination_html <- file.path(
            project_root,
            new_href
          )
          
          destination_js <- file.path(
            src_directory,
            page_js_filename(new_href)
          )
          
          if (
            file.exists(destination_html) &&
            !identical(original_href, new_href)
          ) {
            stop(
              "The file already exists: ",
              destination_html
            )
          }
          
          old_js <- if (!is_new) {
            file.path(
              src_directory,
              page_js_filename(original_href)
            )
          } else {
            NA_character_
          }
          
          if (
            file.exists(destination_js) &&
            !identical(destination_js, old_js)
          ) {
            stop(
              "The file already exists: ",
              destination_js
            )
          }
        }
      }
      
      # Delete pages removed from the draft.
      retained_originals <- stats::na.omit(
        pages$original_href
      )
      
      deleted_hrefs <- setdiff(
        old_pages$href,
        retained_originals
      )
      
      for (deleted_href in deleted_hrefs) {
        
        deleted_html <- file.path(
          project_root,
          deleted_href
        )
        
        deleted_js <- file.path(
          src_directory,
          page_js_filename(deleted_href)
        )
        
        if (file.exists(deleted_html)) {
          result <- unlink(deleted_html)
          
          if (result != 0) {
            stop(
              "Could not delete: ",
              deleted_html
            )
          }
        }
        
        if (file.exists(deleted_js)) {
          result <- unlink(deleted_js)
          
          if (result != 0) {
            stop(
              "Could not delete: ",
              deleted_js
            )
          }
        }
      }
      
      # Create new pages and rename existing pages.
      for (i in seq_len(nrow(pages))) {
        
        page_name <- pages$text[i]
        new_href <- pages$href[i]
        original_href <- pages$original_href[i]
        
        new_html_path <- file.path(
          project_root,
          new_href
        )
        
        new_js_path <- file.path(
          src_directory,
          page_js_filename(new_href)
        )
        
        is_new <- is.na(original_href)
        is_renamed <- !is_new && original_href != new_href
        
        if (is_new) {
          
          template_html <- file.path(
            project_root,
            "page.html"
          )
          
          template_js <- file.path(
            src_directory,
            "page.js"
          )
          
          if (!file.exists(template_html)) {
            stop("Template page.html was not found.")
          }
          
          if (!file.exists(template_js)) {
            stop("Template src/page.js was not found.")
          }
          
          copied_html <- file.copy(
            template_html,
            new_html_path,
            overwrite = FALSE
          )
          
          copied_js <- file.copy(
            template_js,
            new_js_path,
            overwrite = FALSE
          )
          
          if (!copied_html || !copied_js) {
            stop(
              "Could not create files for ",
              page_name,
              "."
            )
          }
          
          set_page_html_module(
            html_path = new_html_path,
            js_filename = page_js_filename(new_href)
          )
          
          set_page_js_title(
            js_path = new_js_path,
            page_name = page_name
          )
          
        } else if (is_renamed) {
          
          old_html_path <- file.path(
            project_root,
            original_href
          )
          
          old_js_path <- file.path(
            src_directory,
            page_js_filename(original_href)
          )
          
          if (!file.exists(old_html_path)) {
            stop(
              "The original HTML file was not found: ",
              old_html_path
            )
          }
          
          if (!file.exists(old_js_path)) {
            stop(
              "The original JavaScript file was not found: ",
              old_js_path
            )
          }
          
          if (!file.rename(old_html_path, new_html_path)) {
            stop(
              "Could not rename ",
              original_href,
              "."
            )
          }
          
          if (!file.rename(old_js_path, new_js_path)) {
            
            # Attempt to undo the HTML rename.
            file.rename(new_html_path, old_html_path)
            
            stop(
              "Could not rename ",
              page_js_filename(original_href),
              "."
            )
          }
          
          set_page_html_module(
            html_path = new_html_path,
            js_filename = page_js_filename(new_href)
          )
          
          set_page_js_title(
            js_path = new_js_path,
            page_name = page_name
          )
          
        } else {
          
          # Existing page whose href has not changed.
          # Updating the title is harmless and also handles a name change
          # that produces the same slug.
          set_page_js_title(
            js_path = new_js_path,
            page_name = page_name
          )
        }
      }
      
      # Preserve the existing default entries where possible.
      home <- current_navigation[
        current_navigation$href == "index.html",
        c("href", "text"),
        drop = FALSE
      ]
      
      if (nrow(home) == 0) {
        home <- data.frame(
          href = "index.html",
          text = "Home",
          stringsAsFactors = FALSE
        )
      }
      
      user_notes <- current_navigation[
        current_navigation$href == "user-notes.html",
        c("href", "text"),
        drop = FALSE
      ]
      
      if (nrow(user_notes) == 0) {
        user_notes <- data.frame(
          href = "user-notes.html",
          text = "User Notes",
          stringsAsFactors = FALSE
        )
      }
      
      custom_navigation <- pages[
        ,
        c("href", "text"),
        drop = FALSE
      ]
      
      if (nrow(custom_navigation) == 0) {
        
        placeholder <- current_navigation[
          current_navigation$href == "page.html",
          c("href", "text"),
          drop = FALSE
        ]
        
        if (nrow(placeholder) == 0) {
          placeholder <- data.frame(
            href = "page.html",
            text = "Page",
            stringsAsFactors = FALSE
          )
        }
        
        new_navigation <- rbind(
          home[1, , drop = FALSE],
          placeholder[1, , drop = FALSE],
          user_notes[1, , drop = FALSE]
        )
        
      } else {
        
        # page.html is omitted as soon as custom pages exist.
        new_navigation <- rbind(
          home[1, , drop = FALSE],
          custom_navigation,
          user_notes[1, , drop = FALSE]
        )
      }
      
      config_text <- paste(
        readLines(config_path, warn = FALSE),
        collapse = "\n"
      )
      
      updated_config <- replace_navigation_in_config(
        config_text,
        new_navigation
      )
      
      writeLines(
        updated_config,
        config_path,
        useBytes = TRUE
      )
      
      config_version(
        config_version() + 1
      )
      
      removeModal()
      
      showNotification(
        "Dashboard pages saved.",
        type = "message"
      )
      
    }, error = function(error) {
      
      showNotification(
        paste(
          "Pages could not be saved:",
          error$message
        ),
        type = "error",
        duration = NULL
      )
    })
  })
  
  ### Edit department ####
  #### Read and parse departments.js ####
  departments_file <- reactive({
    req(folder())
    
    departments_path <- file.path(
      folder(),
      "src",
      "config",
      "departments.js"
    )
    
    validate(
      need(
        file.exists(departments_path),
        "No departments.js file was found."
      )
    )
    
    departments_text <- readLines(
      departments_path,
      warn = FALSE,
      encoding = "UTF-8"
    ) |>
      paste(collapse = "\n")
    
    departments_text <- sub(
      pattern = "^\\s*export\\s+const\\s+departments\\s*=",
      replacement = "var departments =",
      x = departments_text
    )
    
    ctx <- V8::v8()
    ctx$eval(departments_text)
    
    ctx$get("departments")
  })
  
  #### Add the deparment edit modal ####
  observeEvent(input$edit_setting, {
    req(input$edit_setting == 4)
    
    config <- config_file()
    departments <- departments_file()
    
    department_keys <- names(departments)
    
    validate(
      need(
        length(department_keys) > 0,
        "No departments were found in departments.js."
      )
    )
    
    current_department <- config$department
    
    if (
      is.null(current_department) ||
      !current_department %in% department_keys
    ) {
      current_department <- "DoF"
    }
    
    department_labels <- vapply(
      department_keys,
      function(key) {
        department_name <- departments[[key]]$name
        
        if (
          is.null(department_name) ||
          !nzchar(department_name)
        ) {
          return(key)
        }
        
        paste0(
          key,
          " - ",
          department_name
        )
      },
      character(1)
    )
    
    department_choices <- stats::setNames(
      department_keys,
      department_labels
    )
    
    showModal(
      modalDialog(
        title = "Edit department",
        
        selectInput(
          inputId = "new_department",
          label = "Department",
          choices = department_choices,
          selected = current_department,
          width = "100%"
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            inputId = "save_department",
            label = "Save",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  #### Save selected department ####
  observeEvent(input$save_department, {
    req(folder())
    req(input$new_department)
    
    new_department <- input$new_department
    departments <- departments_file()
    
    valid_departments <- names(departments)
    
    if (!new_department %in% valid_departments) {
      showNotification(
        "The selected department is not valid.",
        type = "error"
      )
      return()
    }
    
    config_path <- file.path(
      folder(),
      "src",
      "config",
      "config.js"
    )
    
    if (!file.exists(config_path)) {
      showNotification(
        "No config.js file was found.",
        type = "error"
      )
      return()
    }
    
    config_lines <- readLines(
      config_path,
      warn = FALSE,
      encoding = "UTF-8"
    )
    
    department_line <- grep(
      '^\\s*["\']department["\']\\s*:',
      config_lines
    )
    
    if (length(department_line) != 1) {
      showNotification(
        'Could not uniquely identify the "department" property.',
        type = "error",
        duration = NULL
      )
      return()
    }
    
    existing_indent <- sub(
      '^(\\s*).*',
      '\\1',
      config_lines[department_line]
    )
    
    has_comma <- grepl(
      ',\\s*$',
      config_lines[department_line]
    )
    
    config_lines[department_line] <- paste0(
      existing_indent,
      '"department": "',
      new_department,
      '"',
      if (has_comma) "," else ""
    )
    
    writeLines(
      config_lines,
      config_path,
      useBytes = TRUE
    )
    
    config_version(
      config_version() + 1
    )
    
    removeModal()
    
    showNotification(
      paste0(
        "Department updated to ",
        new_department,
        "."
      ),
      type = "message"
    )
  })
  
  ### Edit portal ####
  
  
  #### Add the portal edit modal ####
  observeEvent(input$edit_setting, {
    req(input$edit_setting == 3)
    
    config <- config_file()
    portals <- list(
      "data" = list(name = "NISRA Data Portal (public)"),
      "pp" = list(name = "NISRA Pre-production Portal (internal)")
    )
    
    portal_keys <- names(portals)
    
    current_portal <- config$portal
    
    if (
      is.null(current_portal) ||
      !current_portal %in% portal_keys
    ) {
      current_portal <- "data"
    }
    
    portal_labels <- vapply(
      portal_keys,
      function(key) {
        portal_name <- portals[[key]]$name
        
        if (
          is.null(portal_name) ||
          !nzchar(portal_name)
        ) {
          return(key)
        }
        
        paste0(
          key,
          " - ",
          portal_name
        )
      },
      character(1)
    )
    
    portal_choices <- stats::setNames(
      portal_keys,
      portal_labels
    )
    
    showModal(
      modalDialog(
        title = "Edit portal",
        
        selectInput(
          inputId = "new_portal",
          label = "Portal",
          choices = portal_choices,
          selected = current_portal,
          width = "100%"
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            inputId = "save_portal",
            label = "Save",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  #### Save selected portal ####
  observeEvent(input$save_portal, {
    req(folder())
    req(input$new_portal)
    
    new_portal <- input$new_portal
    portals <- list(
      "data" = list(name = "NISRA Data Portal (public)"),
      "pp" = list(name = "NISRA Pre-production Portal (internal)")
    )
    
    valid_portals <- names(portals)
    
    if (!new_portal %in% valid_portals) {
      showNotification(
        "The selected portal is not valid.",
        type = "error"
      )
      return()
    }
    
    config_path <- file.path(
      folder(),
      "src",
      "config",
      "config.js"
    )
    
    if (!file.exists(config_path)) {
      showNotification(
        "No config.js file was found.",
        type = "error"
      )
      return()
    }
    
    config_lines <- readLines(
      config_path,
      warn = FALSE,
      encoding = "UTF-8"
    )
    
    portal_line <- grep(
      '^\\s*["\']portal["\']\\s*:',
      config_lines
    )
    
    if (length(portal_line) != 1) {
      showNotification(
        'Could not uniquely identify the "portal" property.',
        type = "error",
        duration = NULL
      )
      return()
    }
    
    existing_indent <- sub(
      '^(\\s*).*',
      '\\1',
      config_lines[portal_line]
    )
    
    has_comma <- grepl(
      ',\\s*$',
      config_lines[portal_line]
    )
    
    config_lines[portal_line] <- paste0(
      existing_indent,
      '"portal": "',
      new_portal,
      '"',
      if (has_comma) "," else ""
    )
    
    writeLines(
      config_lines,
      config_path,
      useBytes = TRUE
    )
    
    config_version(
      config_version() + 1
    )
    
    removeModal()
    
    showNotification(
      paste0(
        "Portal updated to ",
        new_portal,
        "."
      ),
      type = "message"
    )
  })
  
  ### Display Data Portal Tables modal ####
  
  matrix_draft <- reactiveVal(character())
  
  show_matrix_editor <- function() {
    
    showModal(
      modalDialog(
        title = "Edit dashboard data",
        
        #
        # Data Portal section
        #
        h4("NISRA Data Portal"),
        
        tags$p(
          "Add tables from the NISRA Data Portal using their matrix code. ",
          tags$a(
            href = "https://data.nisra.gov.uk/",
            target = "_blank",
            rel = "noopener noreferrer",
            "Browse the NISRA Data Portal"
          ),
          " or ",
          tags$a(
            href = "https://ppdata.nisra.gov.uk/",
            target = "_blank",
            rel = "noopener noreferrer",
            "Browse the NISRA Pre-Production Data Portal"
          ),
          "."
        ),
        
        actionButton(
          inputId = "add_matrix",
          label = "Add Data Portal table",
          icon = icon("plus"),
          class = "btn-success"
        ),
        
        tags$div(
          style = "margin-top: 15px;",
          DT::DTOutput(
            "matrix_editor_table"
          )
        ),
        
        tags$hr(),
        
        #
        # Custom CSV section
        #
        h4("Custom CSV data"),
        
        tags$p(
          paste(
            "Import a prepared CSV containing a single analysis-ready table.",
            "This should not be a full administrative or survey dataset."
          )
        ),
        
        tags$ul(
          tags$li(
            paste(
              "Geographical fields should use NISRA geography codes",
              "rather than place names."
            )
          ),
          tags$li(
            paste(
              "Date or time variables should be stored in a single column",
              "rather than spread across column headings."
            )
          )
        ),
        
        actionButton(
          inputId = "import_custom_csv",
          label = "Import CSV",
          icon = icon("file"),
          class = "btn-default"
        ),
        
        DT::DTOutput("custom_editor_table"),
        
        footer = tagList(
          modalButton(
            "Cancel"
          ),
          actionButton(
            inputId = "save_matrices",
            label = "Save",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  output$custom_editor_table <- DT::renderDT({
    
    config <- config_file()
    
    custom_tables <- if (
      !is.null(config$custom)
    ) {
      as.character(
        unlist(
          config$custom,
          use.names = FALSE
        )
      )
    } else {
      character()
    }
    
    custom_tables <- trimws(
      custom_tables
    )
    
    custom_tables <- custom_tables[
      nzchar(custom_tables)
    ]
    
    if (length(custom_tables) == 0) {
      
      display <- data.frame(
        `Custom CSV table` = paste0(
          "<em>",
          "No custom CSV tables yet.",
          "</em>"
        ),
        Actions = "",
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
    } else {
      
      display <- data.frame(
        `Custom CSV table` = custom_tables,
        
        Actions = vapply(
          seq_along(custom_tables),
          function(i) {
            
            sprintf(
              paste0(
                '<button class="btn btn-danger btn-sm" ',
                'title="Delete" ',
                'onclick="Shiny.setInputValue(',
                '\'delete_custom_table\', %d, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-trash"></i>',
                '</button>'
              ),
              i
            )
          },
          character(1)
        ),
        
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
    
    DT::datatable(
      display,
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        columnDefs = list(
          list(
            targets = 1,
            className = "dt-center",
            width = "80px",
            searchable = FALSE
          )
        )
      )
    )
  })
  
  observeEvent(
    input$delete_custom_table,
    {
      
      config <- config_file()
      
      custom_tables <- if (
        !is.null(config$custom)
      ) {
        as.character(
          unlist(
            config$custom,
            use.names = FALSE
          )
        )
      } else {
        character()
      }
      
      custom_tables <- trimws(
        custom_tables
      )
      
      custom_tables <- custom_tables[
        nzchar(custom_tables)
      ]
      
      delete_index <- as.integer(
        input$delete_custom_table
      )
      
      if (
        is.na(delete_index) ||
        delete_index < 1 ||
        delete_index > length(custom_tables)
      ) {
        showNotification(
          "The selected custom dataset could not be identified.",
          type = "error"
        )
        
        return()
      }
      
      dataset_name <- custom_tables[
        delete_index
      ]
      
      custom_table_pending_delete(
        dataset_name
      )
      
      showModal(
        modalDialog(
          title = paste(
            "Delete",
            dataset_name
          ),
          
          tags$div(
            class = "alert alert-warning",
            
            tags$p(
              tags$strong(
                "This action cannot be undone."
              )
            ),
            
            tags$p(
              paste0(
                "Deleting ",
                dataset_name,
                " may break dashboard functionality if any cards ",
                "or charts currently rely on this dataset."
              )
            ),
            
            tags$p(
              style = "margin-bottom: 0;",
              paste(
                "The dataset will be removed from the dashboard",
                "configuration, metadata and local data files."
              )
            )
          ),
          
          footer = tagList(
            actionButton(
              inputId = "cancel_delete_custom_table",
              label = "Cancel"
            ),
            
            actionButton(
              inputId = "confirm_delete_custom_table",
              label = "Delete dataset",
              icon = icon("trash"),
              class = "btn-danger"
            )
          ),
          
          easyClose = FALSE
        )
      )
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$confirm_delete_custom_table,
    {
      
      dataset_name <- custom_table_pending_delete()
      
      req(dataset_name)
      req(folder())
      
      config <- config_file()
      
      custom_tables <- if (
        !is.null(config$custom)
      ) {
        as.character(
          unlist(
            config$custom,
            use.names = FALSE
          )
        )
      } else {
        character()
      }
      
      custom_tables <- trimws(
        custom_tables
      )
      
      custom_tables <- custom_tables[
        nzchar(custom_tables)
      ]
      
      if (!dataset_name %in% custom_tables) {
        showNotification(
          "The selected custom dataset could no longer be found.",
          type = "error"
        )
        
        custom_table_pending_delete(
          NULL
        )
        
        return()
      }
      
      config_path <- file.path(
        folder(),
        "src",
        "config",
        "config.js"
      )
      
      data_json_path <- file.path(
        folder(),
        "public",
        "data",
        "data.json"
      )
      
      csv_path <- file.path(
        folder(),
        "public",
        "data",
        paste0(
          dataset_name,
          ".csv"
        )
      )
      
      original_config <- readLines(
        config_path,
        warn = FALSE,
        encoding = "UTF-8"
      )
      
      data_json_existed <- file.exists(
        data_json_path
      )
      
      original_data_json <- if (
        data_json_existed
      ) {
        readLines(
          data_json_path,
          warn = FALSE,
          encoding = "UTF-8"
        )
      } else {
        character()
      }
      
      csv_existed <- file.exists(
        csv_path
      )
      
      original_csv <- if (
        csv_existed
      ) {
        
        connection <- file(
          csv_path,
          open = "rb"
        )
        
        bytes <- readBin(
          connection,
          what = "raw",
          n = file.info(csv_path)$size
        )
        
        close(
          connection
        )
        
        bytes
        
      } else {
        raw()
      }
      
      updated_custom <- custom_tables[
        custom_tables != dataset_name
      ]
      
      config_text <- paste(
        original_config,
        collapse = "\n"
      )
      
      updated_config <- replace_custom_in_config(
        config_text = config_text,
        custom_tables = updated_custom
      )
      
      all_data <- if (
        data_json_existed &&
        file.info(data_json_path)$size > 0
      ) {
        jsonlite::read_json(
          data_json_path,
          simplifyVector = FALSE
        )
      } else {
        list()
      }
      
      all_data[[dataset_name]] <- NULL
      
      tryCatch(
        {
          
          writeLines(
            updated_config,
            config_path,
            useBytes = TRUE
          )
          
          jsonlite::write_json(
            all_data,
            data_json_path,
            pretty = TRUE,
            auto_unbox = TRUE
          )
          
          if (file.exists(csv_path)) {
            unlink(
              csv_path
            )
          }
          
          config_version(
            config_version() + 1
          )
          
          loaded_tables_version(
            loaded_tables_version() + 1
          )
          
          custom_table_pending_delete(
            NULL
          )
          
          show_matrix_editor()
          
          showNotification(
            paste(
              dataset_name,
              "was deleted."
            ),
            type = "message"
          )
        },
        
        error = function(error) {
          
          writeLines(
            original_config,
            config_path,
            useBytes = TRUE
          )
          
          if (data_json_existed) {
            writeLines(
              original_data_json,
              data_json_path,
              useBytes = TRUE
            )
          }
          
          if (csv_existed) {
            
            connection <- file(
              csv_path,
              open = "wb"
            )
            
            writeBin(
              original_csv,
              connection
            )
            
            close(
              connection
            )
          }
          
          showNotification(
            paste(
              "The custom dataset could not be deleted:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
        }
      )
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$cancel_delete_custom_table,
    {
      
      custom_table_pending_delete(
        NULL
      )
      
      show_matrix_editor()
    },
    ignoreInit = TRUE
  )
  
  show_custom_variable_classification_modal <- function() {
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    csv_data <- import_data$data
    
    showModal(
      modalDialog(
        title = paste0(
          "Classify variables - ",
          import_data$dataset_name
        ),
        
        tags$p(
          paste(
            "Classify each CSV column according to the role",
            "it will have in the dashboard."
          )
        ),
        
        tags$div(
          class = "alert alert-info",
          
          tags$p(
            style = "margin-bottom: 0;",
            paste(
              "At least one column must be classified as Numeric.",
              "All Numeric columns will be grouped together as",
              'the synthetic "Values" variable.'
            )
          )
        ),
        
        uiOutput(
          "custom_variable_classification_ui"
        ),
        
        footer = tagList(
          actionButton(
            inputId = "cancel_custom_variable_classification",
            label = "Cancel"
          ),
          
          actionButton(
            inputId = "continue_custom_variable_classification",
            label = "Continue",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  observeEvent(
    input$cancel_custom_variable_classification,
    {
      
      pending_custom_import(
        NULL
      )
      
      show_matrix_editor()
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$edit_setting, {
    req(input$edit_setting == 5)
    
    config <- config_file()
    
    matrices <- config$matrix
    
    if (is.null(matrices)) {
      matrices <- character()
    }
    
    matrices <- as.character(
      unlist(
        matrices,
        use.names = FALSE
      )
    )
    
    matrices <- trimws(matrices)
    
    matrices <- matrices[
      nzchar(matrices) &
        !matrices %in% c(
          "EXAMPLETABLE1",
          "EXAMPLETABLE2"
        )
    ]
    
    matrix_draft(matrices)
    
    show_matrix_editor()
  })
  
  
  output$matrix_editor_table <- DT::renderDT({
    
    matrices <- matrix_draft()
    
    if (length(matrices) == 0) {
      
      display <- data.frame(
        `Data Portal table` = paste0(
          "<em>",
          "No Data Portal tables yet.",
          "</em>"
        ),
        Actions = "",
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
    } else {
      
      display <- data.frame(
        `Data Portal table` = matrices,
        
        Actions = vapply(
          seq_along(matrices),
          function(i) {
            
            sprintf(
              paste0(
                '<button class="btn btn-danger btn-sm" ',
                'title="Delete" ',
                'onclick="Shiny.setInputValue(',
                '\'delete_matrix\', %d, ',
                '{priority:\'event\'})">',
                '<i class="fa fa-trash"></i>',
                '</button>'
              ),
              i
            )
            
          },
          character(1)
        ),
        
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
    
    DT::datatable(
      display,
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        
        columnDefs = list(
          list(
            targets = 1,
            className = "dt-center",
            width = "80px",
            searchable = FALSE
          )
        )
      )
    )
  })
  
  ### Add data portal table ####
  observeEvent(input$add_matrix, {
    
    showModal(
      
      modalDialog(
        
        title = "Add Data Portal table",
        
        textInput(
          "new_matrix",
          "Matrix name"
        ),
        
        footer = tagList(
          actionButton(
            "cancel_add_matrix",
            "Cancel"
          ),
          actionButton(
            "confirm_add_matrix",
            "Add",
            class = "btn-primary"
          )
        ),
        
        easyClose = FALSE
        
      )
      
    )
    
  })
  
  ### Import custom CSV ####
  
  
  observeEvent(
    input$import_custom_csv,
    {
      
      req(folder())
      
      config <- config_file()
      
      suggested_name <- suggest_custom_dataset_name(
        project_root = folder(),
        config = config
      )
      
      showModal(
        modalDialog(
          title = "Import CSV",
          
          tags$div(
            class = "alert alert-info",
            
            tags$p(
              paste(
                "Choose a prepared CSV containing a single",
                "analysis-ready table."
              )
            ),
            
            tags$ul(
              tags$li(
                paste(
                  "Geographical fields should use NISRA geography codes",
                  "rather than place names."
                )
              ),
              tags$li(
                paste(
                  "Date or time variables should be stored in a single column",
                  "rather than spread across column headings."
                )
              )
            )
          ),
          
          fileInput(
            inputId = "custom_csv_file",
            label = "CSV file",
            accept = c(
              ".csv",
              "text/csv",
              "text/comma-separated-values"
            ),
            width = "100%"
          ),
          
          textInput(
            inputId = "custom_csv_name",
            label = "Dataset short name",
            value = suggested_name,
            width = "100%"
          ),
          
          tags$p(
            class = "help-block",
            paste(
              "Use a short name of no more than 10 characters.",
              "Only uppercase letters and numbers are allowed.",
              "This will be used internally in place of a Data Portal matrix code."
            )
          ),
          
          textInput(
            inputId = "custom_csv_title",
            label = "Dataset title",
            value = "",
            width = "100%",
            placeholder = "Enter a descriptive title for this dataset"
          ),
          
          dateInput(
            inputId = "custom_csv_updated",
            label = "Dataset updated date",
            value = Sys.Date(),
            format = "dd/mm/yyyy",
            width = "100%"
          ),
          
          footer = tagList(
            actionButton(
              inputId = "cancel_import_custom_csv",
              label = "Back"
            ),
            
            actionButton(
              inputId = "continue_import_custom_csv",
              label = "Continue",
              class = "btn-primary"
            )
          ),
          
          size = "l",
          easyClose = FALSE
        )
      )
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$cancel_add_matrix, {
    show_matrix_editor()
  })
  
  observeEvent(
    input$cancel_import_custom_csv,
    {
      show_matrix_editor()
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$continue_import_custom_csv,
    {
      
      req(folder())
      
      uploaded_file <- input$custom_csv_file
      
      if (
        is.null(uploaded_file) ||
        nrow(uploaded_file) != 1
      ) {
        showNotification(
          "Choose a CSV file to import.",
          type = "error"
        )
        
        return()
      }
      
      file_extension <- tolower(
        tools::file_ext(
          uploaded_file$name
        )
      )
      
      if (!identical(
        file_extension,
        "csv"
      )) {
        showNotification(
          "The selected file must be a CSV file.",
          type = "error"
        )
        
        return()
      }
      
      config <- config_file()
      
      name_validation <- validate_custom_dataset_name(
        dataset_name = input$custom_csv_name,
        project_root = folder(),
        config = config
      )
      
      if (!isTRUE(
        name_validation$valid
      )) {
        showNotification(
          name_validation$message,
          type = "error"
        )
        
        return()
      }
      
      dataset_title <- trimws(
        as.character(
          input$custom_csv_title
        )
      )
      
      if (!nzchar(dataset_title)) {
        showNotification(
          "Enter a dataset title.",
          type = "error"
        )
        
        return()
      }
      
      updated_date <- input$custom_csv_updated
      
      if (
        is.null(updated_date) ||
        is.na(updated_date)
      ) {
        showNotification(
          "Enter the date the dataset was updated.",
          type = "error"
        )
        
        return()
      }
      
      #
      # Validate that the uploaded CSV can actually be read.
      #
      csv_data <- tryCatch(
        {
          read_custom_csv(
            uploaded_file$datapath
          )
        },
        error = function(error) {
          
          showNotification(
            paste(
              "The CSV file could not be read:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
          
          NULL
        }
      )
      
      if (is.null(csv_data)) {
        showNotification(
          "The CSV file could not be read.",
          type = "error"
        )
        
        return()
      }
      
      if (ncol(csv_data) < 1) {
        showNotification(
          "The CSV file does not contain any columns.",
          type = "error"
        )
        
        return()
      }
      
      if (nrow(csv_data) < 1) {
        showNotification(
          "The CSV file does not contain any data rows.",
          type = "error"
        )
        
        return()
      }
      
      variable_types <- vapply(
        names(csv_data),
        function(variable_name) {
          
          suggest_custom_variable_type(
            values = csv_data[[variable_name]],
            variable_name = variable_name
          )
        },
        character(1)
      )
      
      pending_custom_import(
        list(
          original_filename =
            uploaded_file$name,
          
          dataset_name =
            name_validation$name,
          
          dataset_title =
            dataset_title,
          
          updated =
            as.character(
              updated_date
            ),
          
          data =
            csv_data,
          
          suggested_types =
            variable_types
        )
      )
      
      show_custom_variable_classification_modal()
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$confirm_add_matrix, {
    
    matrix_name <- toupper(
      trimws(input$new_matrix)
    )
    
    if (!nzchar(matrix_name)) {
      showNotification(
        "Enter a matrix name.",
        type = "error"
      )
      return()
    }
    
    matrices <- matrix_draft()
    
    if (matrix_name %in% toupper(matrices)) {
      showNotification(
        "That matrix already exists.",
        type = "error"
      )
      return()
    }
    
    notification_id <- showNotification(
      paste0(
        "Checking matrix ",
        matrix_name,
        "..."
      ),
      type = "message",
      duration = NULL,
      closeButton = FALSE
    )
    
    config <- config_file()
    current_portal <- config$portal
    verification <- verify_matrix(matrix_name, current_portal)
    
    removeNotification(notification_id)
    
    if (!verification$valid) {
      showNotification(
        verification$message,
        type = "error",
        duration = NULL
      )
      return()
    }
    
    matrices <- c(
      matrices,
      verification$matrix
    )
    
    matrix_draft(matrices)
    
    show_matrix_editor()
    
    showNotification(
      verification$message,
      type = "message"
    )
  })
  
  observeEvent(input$delete_matrix, {
    
    matrices <- matrix_draft()
    
    matrices <- matrices[-input$delete_matrix]
    
    matrix_draft(matrices)
    
  })
  
  ### Save Matrix ####
  observeEvent(input$save_matrices, {
    
    config <- config_file()
    
    original_matrices <- if (
      !is.null(config$matrix)
    ) {
      as.character(
        unlist(
          config$matrix,
          use.names = FALSE
        )
      )
    } else {
      character()
    }
    
    original_matrices <- trimws(
      original_matrices
    )
    
    original_matrices <- original_matrices[
      nzchar(original_matrices) &
        !original_matrices %in% c(
          "EXAMPLETABLE1",
          "EXAMPLETABLE2"
        )
    ]
    
    updated_matrices <- matrix_draft()
    
    removed_matrices <- setdiff(
      original_matrices,
      updated_matrices
    )
    
    config_path <- file.path(
      folder(),
      "src",
      "config",
      "config.js"
    )
    
    config_text <- paste(
      readLines(
        config_path,
        warn = FALSE,
        encoding = "UTF-8"
      ),
      collapse = "\n"
    )
    
    updated_config <- replace_matrix_in_config(
      config_text,
      updated_matrices
    )
    
    writeLines(
      updated_config,
      config_path,
      useBytes = TRUE
    )
    
    data_script <- file.path(
      folder(),
      "src",
      "r",
      "data.R"
    )
    
    if (!file.exists(data_script)) {
      stop("data.R was not found.")
    }
    
    old_wd <- getwd()
    on.exit(
      setwd(old_wd),
      add = TRUE
    )
    
    setwd(
      folder()
    )
    
    source(
      data_script,
      local = new.env(
        parent = globalenv()
      )
    )
    
    #
    # Only remove old CSV files after data.R has
    # completed successfully.
    #
    if (length(removed_matrices) > 0) {
      
      for (matrix_name in removed_matrices) {
        
        csv_path <- file.path(
          folder(),
          "public",
          "data",
          paste0(
            matrix_name,
            ".csv"
          )
        )
        
        if (file.exists(csv_path)) {
          unlink(
            csv_path
          )
        }
      }
    }
    
    loaded_tables_version(
      loaded_tables_version() + 1
    )
    
    config_version(
      config_version() + 1
    )
    
    removeModal()
    
    showNotification(
      "Data Portal tables saved.",
      type = "message"
    )
  })
  
  # Home page design tab ####
  
  ## Clear home page content button ####
  observeEvent(input$clear_homepage_content, {
    
    req(folder())
    
    showModal(
      modalDialog(
        title = "Clear homepage content?",
        
        tags$p(
          paste(
            "This will remove the example content from index.html",
            "and the example value-insertion code from src/index.js."
          )
        ),
        
        tags$p(
          tags$strong(
            "The dashboard layout, information heading and SVG icon will remain."
          )
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          
          actionButton(
            inputId = "confirm_clear_homepage_content",
            label = "Clear content",
            icon = icon("eraser"),
            class = "btn-danger"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  observeEvent(input$confirm_clear_homepage_content, {
    
    req(folder())
    
    tryCatch(
      {
        clear_homepage_files(
          project_root = folder()
        )
        
        updateTextInput(
          session = session,
          inputId = "homepage_strapline",
          value = ""
        )
        
        updateTextAreaInput(
          session = session,
          inputId = "homepage_dashboard_information",
          value = ""
        )
        
        removeModal()
        
        showNotification(
          "Homepage content cleared.",
          type = "message"
        )
      },
      error = function(error) {
        showNotification(
          paste(
            "Homepage content could not be cleared:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  ## Edit strapline ####
  observeEvent(input$save_homepage_strapline, {
    
    req(folder())
    
    strapline <- trimws(
      input$homepage_strapline
    )
    
    if (!nzchar(strapline)) {
      showNotification(
        "Enter a homepage strapline.",
        type = "error"
      )
      
      return()
    }
    
    tryCatch(
      {
        update_homepage_strapline(
          project_root = folder(),
          strapline = strapline
        )
        
        showNotification(
          "Homepage strapline updated.",
          type = "message"
        )
      },
      error = function(error) {
        showNotification(
          paste(
            "Homepage strapline could not be updated:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  ## Edit number of cards on home page ####
  
  observeEvent(folder(), {
    
    existing_count <- tryCatch(
      count_homepage_cards(
        project_root = folder()
      ),
      error = function(error) {
        NULL
      }
    )
    
    if (!is.null(existing_count)) {
      updateNumericInput(
        session = session,
        inputId = "homepage_card_count",
        value = existing_count
      )
    }
    
  }, ignoreInit = TRUE)
  
  observe({
    req(folder())
    
    strapline <- tryCatch(
      read_homepage_strapline(
        project_root = folder()
      ),
      error = function(error) {
        ""
      }
    )
    
    updateTextInput(
      session = session,
      inputId = "homepage_strapline",
      value = strapline
    )
  })
  
  ## Save number of homepage cards ####
  
  observeEvent(input$save_homepage_card_count, {
    
    req(folder())
    req(input$homepage_card_count)
    
    requested_count <- as.integer(
      input$homepage_card_count
    )
    
    if (
      is.na(requested_count) ||
      requested_count < 1 ||
      requested_count > 9
    ) {
      showNotification(
        "Choose between 1 and 9 cards.",
        type = "error"
      )
      
      return()
    }
    
    tryCatch(
      {
        update_homepage_card_count(
          project_root = folder(),
          card_count = requested_count
        )
        
        homepage_card_editor_count(
          requested_count
        )
        
        showNotification(
          paste0(
            "Homepage updated to ",
            requested_count,
            if (requested_count == 1) {
              " card."
            } else {
              " cards."
            }
          ),
          type = "message"
        )
      },
      error = function(error) {
        showNotification(
          paste(
            "The homepage cards could not be updated:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  ## Accordions to edit cards
  
  homepage_card_editor_count <- reactiveVal(0)
  
  homepage_card_values <- reactiveVal(
    list()
  )
  
  observe({
    req(folder())
    
    card_values <- tryCatch(
      read_homepage_card_values(
        project_root = folder()
      ),
      error = function(error) {
        showNotification(
          paste(
            "Existing homepage card content could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        list()
      }
    )
    
    card_count <- length(
      card_values
    )
    
    homepage_card_values(
      card_values
    )
    
    homepage_card_editor_count(
      card_count
    )
    
    if (card_count > 0) {
      updateNumericInput(
        session = session,
        inputId = "homepage_card_count",
        value = card_count
      )
    }
  })
  
  output$homepage_card_editors <- renderUI({
    
    req(folder())
    
    card_count <- homepage_card_editor_count()
    
    if (
      length(card_count) != 1 ||
      is.na(card_count) ||
      card_count < 1
    ) {
      return(
        tags$em(
          "No homepage cards were found."
        )
      )
    }
    
    config <- config_file()
    navigation <- config$navigation
    
    default_hrefs <- c(
      "index.html",
      "page.html",
      "user-notes.html"
    )
    
    custom_pages <- navigation[
      !navigation$href %in% default_hrefs,
      c("href", "text"),
      drop = FALSE
    ]
    
    page_choices <- c(
      "No page link" = "",
      stats::setNames(
        custom_pages$href,
        custom_pages$text
      )
    )
    
    accordion_id <- "homepage-card-accordion"
    
    tags$div(
      id = accordion_id,
      class = "panel-group",
      role = "tablist",
      `aria-multiselectable` = "false",
      
      lapply(
        seq_len(card_count),
        function(card_number) {
          
          card_values <- homepage_card_values()
          
          current_values <- if (
            card_number <= length(card_values)
          ) {
            card_values[[card_number]]
          } else {
            list(
              top_line = "",
              value = "",
              unit = "",
              bottom_line = "",
              page_href = ""
            )
          }
          
          pending_calculation <- card_calculations[[
            as.character(card_number)
          ]]
          
          if (!is.null(pending_calculation)) {
            
            current_values$value <- format_card_calculation_value(
              value = pending_calculation$raw_value,
              decimal_places = pending_calculation$decimal_places,
              comma_separator = pending_calculation$comma_separator
            )
          }
          
          #
          # Preserve unsaved editor values if this accordion is
          # rebuilt after a calculation.
          #
          live_top_line <- isolate(
            input[[
              paste0(
                "card_",
                card_number,
                "_top_line"
              )
            ]]
          )
          
          if (!is.null(live_top_line)) {
            current_values$top_line <- live_top_line
          }
          
          live_unit <- isolate(
            input[[
              paste0(
                "card_",
                card_number,
                "_unit"
              )
            ]]
          )
          
          if (!is.null(live_unit)) {
            current_values$unit <- live_unit
          }
          
          live_bottom_line <- isolate(
            input[[
              paste0(
                "card_",
                card_number,
                "_bottom_line"
              )
            ]]
          )
          
          if (!is.null(live_bottom_line)) {
            current_values$bottom_line <- live_bottom_line
          }
          
          live_page_href <- isolate(
            input[[
              paste0(
                "card_",
                card_number,
                "_page"
              )
            ]]
          )
          
          if (!is.null(live_page_href)) {
            current_values$page_href <- live_page_href
          }
          
          heading_id <- paste0(
            "homepage-card-heading-",
            card_number
          )
          
          collapse_id <- paste0(
            "homepage-card-collapse-",
            card_number
          )
          
          is_open <- card_number == active_homepage_card_accordion()
          
          tags$div(
            class = "panel panel-default",
            
            tags$div(
              class = "panel-heading",
              role = "tab",
              id = heading_id,
              
              tags$h4(
                class = "panel-title",
                
                tags$a(
                  class = if (is_open) {
                    ""
                  } else {
                    "collapsed"
                  },
                  role = "button",
                  href = "javascript:void(0);",
                  `data-toggle` = "collapse",
                  `data-parent` = paste0(
                    "#",
                    accordion_id
                  ),
                  `data-target` = paste0(
                    "#",
                    collapse_id
                  ),
                  `aria-expanded` = if (is_open) {
                    "true"
                  } else {
                    "false"
                  },
                  `aria-controls` = collapse_id,
                  
                  tags$span(
                    paste(
                      "Card",
                      card_number
                    )
                  ),
                  
                  tags$span(
                    class = "pull-right",
                    icon("chevron-down")
                  )
                )
              )
            ),
            
            tags$div(
              id = collapse_id,
              class = paste(
                "panel-collapse collapse",
                if (is_open) {
                  "in"
                } else {
                  ""
                }
              ),
              role = "tabpanel",
              `aria-labelledby` = heading_id,
              
              tags$div(
                class = "panel-body",
                
                tags$div(
                  class = "alert alert-info",
                  
                  tags$p(
                    style = "margin-bottom: 8px;",
                    
                    paste(
                      "Use the fields below to construct a short,",
                      "user-friendly sentence that communicates one key message."
                    )
                  ),
                  
                  tags$p(
                    style = "margin-bottom: 0;",
                    
                    "You can insert dynamic years in the Top line or Bottom line using ",
                    
                    tags$code("<<latest-year>>"),
                    ", ",
                    tags$code("<<last-year>>"),
                    " or ",
                    tags$code("<<first-year>>"),
                    "."
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "card_",
                    card_number,
                    "_top_line"
                  ),
                  label = "Top line",
                  value = current_values$top_line,
                  width = "100%"
                ),
                
                tags$div(
                  style = paste(
                    "display: flex;",
                    "align-items: flex-end;",
                    "gap: 12px;"
                  ),
                  
                  tags$div(
                    style = "flex: 2;",
                    
                    tags$div(
                      class = "form-group",
                      
                      tags$label(
                        `for` = paste0(
                          "card_",
                          card_number,
                          "_value"
                        ),
                        "Value"
                      ),
                      
                      tags$div(
                        class = "input-group",
                        
                        tags$input(
                          id = paste0(
                            "card_",
                            card_number,
                            "_value"
                          ),
                          type = "text",
                          class = "form-control",
                          value = current_values$value,
                          readonly = "readonly",
                          placeholder = "No value calculated"
                        ),
                        
                        tags$span(
                          class = "input-group-btn",
                          
                          actionButton(
                            inputId = paste0(
                              "calculate_card_",
                              card_number
                            ),
                            label = "Calculate",
                            icon = icon("calculator"),
                            class = "btn-default"
                          )
                        )
                      )
                    )
                  ),
                  
                  tags$div(
                    style = "flex: 1;",
                    
                    textInput(
                      inputId = paste0(
                        "card_",
                        card_number,
                        "_unit"
                      ),
                      label = "Unit",
                      value = current_values$unit,
                      width = "100%"
                    )
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "card_",
                    card_number,
                    "_bottom_line"
                  ),
                  label = "Bottom line",
                  value = current_values$bottom_line,
                  width = "100%"
                ),
                
                selectInput(
                  inputId = paste0(
                    "card_",
                    card_number,
                    "_page"
                  ),
                  label = "Link to page",
                  choices = page_choices,
                  selected = if (
                    current_values$page_href %in%
                    unname(page_choices)
                  ) {
                    current_values$page_href
                  } else {
                    ""
                  },
                  width = "100%"
                ),
                
                actionButton(
                  inputId = paste0(
                    "save_card_",
                    card_number
                  ),
                  label = "Save card changes",
                  icon = icon("save"),
                  class = "btn-primary"
                )
              )
            )
          )
        }
      )
    )
  })
  
  ### Link in footer ####
  
  lapply(
    seq_len(9),
    function(card_number) {
      
      local({
        current_card <- card_number
        
        observeEvent(
          input[[
            paste0(
              "save_card_",
              current_card
            )
          ]],
          {
            req(folder())
            
            if (
              current_card >
              homepage_card_editor_count()
            ) {
              return()
            }
            
            selected_href <- input[[
              paste0(
                "card_",
                current_card,
                "_page"
              )
            ]]
            
            if (is.null(selected_href)) {
              selected_href <- ""
            }
            
            selected_href <- as.character(
              selected_href
            )
            
            top_line <- input[[
              paste0(
                "card_",
                current_card,
                "_top_line"
              )
            ]]
            
            stored_calculation <- card_calculations[[
              as.character(current_card)
            ]]
            
            if (is.null(stored_calculation)) {
              showNotification(
                paste0(
                  "Calculate a value for card ",
                  current_card,
                  " before saving."
                ),
                type = "error"
              )
              
              return()
            }
            
            #
            # Determine whether this card's matrix needs
            # its own dynamic year variables.
            #
            matrix <- stored_calculation$matrix
            
            homepage_js_path <- file.path(
              folder(),
              "src",
              "index.js"
            )
            
            if (!file.exists(homepage_js_path)) {
              showNotification(
                "src/index.js was not found.",
                type = "error"
              )
              return()
            }
            
            js_lines <- readLines(
              homepage_js_path,
              warn = FALSE,
              encoding = "UTF-8"
            )
            
            needs_own_years <- matrix_needs_own_year_variables(
              project_root = folder(),
              matrix = matrix,
              js_lines = js_lines
            )
            
            year_prefix <- if (
              isTRUE(needs_own_years)
            ) {
              matrix
            } else {
              NULL
            }
            
            unit <- input[[
              paste0(
                "card_",
                current_card,
                "_unit"
              )
            ]]
            
            bottom_line <- input[[
              paste0(
                "card_",
                current_card,
                "_bottom_line"
              )
            ]]
            
            config <- config_file()
            navigation <- config$navigation
            
            selected_text <- ""
            
            if (nzchar(selected_href)) {
              matching_page <- navigation[
                navigation$href == selected_href,
                ,
                drop = FALSE
              ]
              
              if (nrow(matching_page) != 1) {
                showNotification(
                  "The selected page could not be identified.",
                  type = "error"
                )
                return()
              }
              
              selected_text <- as.character(
                matching_page$text[1]
              )
            }
            
            tryCatch(
              {
                update_homepage_card_body(
                  project_root = folder(),
                  card_number = current_card,
                  top_line = top_line,
                  unit = unit,
                  bottom_line = bottom_line,
                  year_prefix = year_prefix
                )
                
                update_homepage_card_value_js(
                  project_root = folder(),
                  card_number = current_card,
                  calculation = stored_calculation,
                  year_prefix = year_prefix,
                  use_matrix_years = needs_own_years
                )
                
                update_homepage_card_link(
                  project_root = folder(),
                  card_number = current_card,
                  page_href = selected_href,
                  page_text = selected_text
                )
                
                homepage_card_values(
                  read_homepage_card_values(
                    project_root = folder()
                  )
                )
                
                showNotification(
                  paste0(
                    "Card ",
                    current_card,
                    " updated."
                  ),
                  type = "message"
                )
              },
              error = function(error) {
                showNotification(
                  paste(
                    paste0(
                      "Card ",
                      current_card,
                      " could not be updated:"
                    ),
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
              }
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ## Calculate home page values ####
  active_calculation_card <- reactiveVal(NULL)
  
  active_calculation_context <- reactiveVal("homepage")
  
  calculation_data <- reactiveVal(NULL)
  
  active_homepage_card_accordion <- reactiveVal(1L)
  
  card_calculations <- reactiveValues()
  
  load_calculation_matrix <- function(matrix) {
    
    req(folder())
    req(matrix)
    
    result <- tryCatch(
      read_card_calculation_data(
        project_root = folder(),
        matrix = matrix
      ),
      error = function(error) {
        showNotification(
          paste(
            "The table could not be loaded:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        NULL
      }
    )
    
    calculation_data(result)
  }
  
  show_card_calculation_modal <- function(
  card_number,
  context = "homepage"
  ) {
    
    active_calculation_context(context)
    
    files <- loaded_table_files()
    metadata <- loaded_table_metadata()
    
    if (length(files) == 0) {
      showNotification(
        "No Data Portal tables have been loaded.",
        type = "error"
      )
      
      return()
    }
    
    matrices <- tools::file_path_sans_ext(
      basename(files)
    )
    
    matrix_labels <- vapply(
      matrices,
      function(matrix) {
        
        table_metadata <- metadata[[matrix]]
        
        label <- if (
          !is.null(table_metadata) &&
          !is.null(table_metadata$label) &&
          length(table_metadata$label) > 0 &&
          nzchar(as.character(table_metadata$label)[1])
        ) {
          as.character(table_metadata$label)[1]
        } else {
          matrix
        }
        
        paste0(
          label,
          " (",
          matrix,
          ")"
        )
      },
      character(1)
    )
    
    matrix_choices <- stats::setNames(
      matrices,
      matrix_labels
    )
    
    saved_calculation <- if (
      identical(context, "page")
    ) {
      page_card_calculations[[
        as.character(card_number)
      ]]
    } else {
      card_calculations[[
        as.character(card_number)
      ]]
    }
    
    selected_matrix <- if (
      !is.null(saved_calculation) &&
      saved_calculation$matrix %in% matrices
    ) {
      saved_calculation$matrix
    } else {
      matrices[1]
    }
    
    selected_decimals <- if (
      !is.null(saved_calculation)
    ) {
      saved_calculation$decimal_places
    } else {
      0
    }
    
    selected_comma <- if (
      !is.null(saved_calculation)
    ) {
      isTRUE(
        saved_calculation$comma_separator
      )
    } else {
      FALSE
    }
    
    active_calculation_card(
      card_number
    )
    
    showModal(
      modalDialog(
        title = paste(
          "Calculate value for card",
          card_number
        ),
        
        h4("Select data"),
        
        selectInput(
          inputId = "calculation_matrix",
          label = "Data Portal table",
          choices = matrix_choices,
          selected = selected_matrix,
          width = "100%"
        ),
        
        tags$div(
          style = "margin-top: 15px;",
          
          DT::DTOutput(
            "calculation_table_preview"
          )
        ),
        
        tags$hr(),
        
        h4("Filter data"),
        
        uiOutput(
          "calculation_filters_ui"
        ),
        
        tags$div(
          class = "well",
          style = paste(
            "margin-top: 15px;",
            "margin-bottom: 15px;"
          ),
          
          tags$strong(
            "Current value"
          ),
          
          tags$div(
            style = paste(
              "font-size: 2em;",
              "margin-top: 5px;"
            ),
            
            textOutput(
              "calculation_current_value",
              inline = TRUE
            )
          )
        ),
        
        fluidRow(
          column(
            width = 6,
            
            numericInput(
              inputId = "calculation_decimal_places",
              label = "Number of decimal places",
              value = selected_decimals,
              min = 0,
              max = 10,
              step = 1,
              width = "100%"
            )
          ),
          
          column(
            width = 6,
            
            tags$div(
              style = "margin-top: 25px;",
              
              checkboxInput(
                inputId = "calculation_comma_separator",
                label = "Use comma separator",
                value = selected_comma
              )
            )
          )
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          
          actionButton(
            inputId = "finish_card_calculation",
            label = "Done",
            icon = icon("check"),
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
    
    load_calculation_matrix(
      selected_matrix
    )
  }
  
  ## Connect each Calculate button ####
  lapply(
    seq_len(9),
    function(card_number) {
      
      local({
        
        current_card <- card_number
        
        observeEvent(
          input[[
            paste0(
              "calculate_card_",
              current_card
            )
          ]],
          {
            req(folder())
            
            if (
              current_card >
              homepage_card_editor_count()
            ) {
              return()
            }
            
            active_homepage_card_accordion(
              current_card
            )
            
            show_card_calculation_modal(
              current_card
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  lapply(
    seq_len(6),
    function(card_number) {
      
      local({
        
        current_card <- card_number
        
        observeEvent(
          input[[
            paste0(
              "calculate_page_card_",
              current_card
            )
          ]],
          {
            req(folder())
            req(selected_page_design())
            
            if (
              current_card >
              page_card_editor_count()
            ) {
              return()
            }
            
            active_page_card_accordion(
              current_card
            )
            
            show_card_calculation_modal(
              card_number = current_card,
              context = "page"
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Read the selected CSV ####
  observeEvent(
    input$calculation_matrix,
    {
      load_calculation_matrix(
        input$calculation_matrix
      )
    },
    ignoreInit = TRUE
  )
  
  ### Render the dynamic filters ####
  output$calculation_filters_ui <- renderUI({
    
    data_definition <- calculation_data()
    
    req(data_definition)
    
    saved_calculation <- if (
      identical(
        active_calculation_context(),
        "page"
      )
    ) {
      page_card_calculations[[
        as.character(
          active_calculation_card()
        )
      ]]
    } else {
      card_calculations[[
        as.character(
          active_calculation_card()
        )
      ]]
    }
    
    same_saved_matrix <- (
      !is.null(saved_calculation) &&
        identical(
          saved_calculation$matrix,
          data_definition$matrix
        )
    )
    
    row_filter_controls <- lapply(
      data_definition$row_filters,
      function(filter_definition) {
        
        selected_values <- if (
          same_saved_matrix &&
          !is.null(
            saved_calculation$filters[[
              filter_definition$input_id
            ]]
          )
        ) {
          saved_calculation$filters[[
            filter_definition$input_id
          ]]
        } else {
          character()
        }
        
        selectizeInput(
          inputId = filter_definition$input_id,
          label = filter_definition$label,
          choices = filter_definition$choices,
          selected = selected_values,
          multiple = TRUE,
          width = "100%",
          options = list(
            plugins = list(
              "remove_button"
            )
          )
        )
      }
    )
    
    selected_pivot_columns <- if (
      same_saved_matrix &&
      !is.null(
        saved_calculation$selected_columns
      )
    ) {
      intersect(
        saved_calculation$selected_columns,
        data_definition$pivot_columns
      )
    } else {
      character()
    }
    
    tagList(
      row_filter_controls,
      
      selectizeInput(
        inputId = "calculation_pivot_columns",
        label = data_definition$pivot_label,
        choices = data_definition$pivot_columns,
        selected = selected_pivot_columns,
        multiple = TRUE,
        width = "100%",
        options = list(
          plugins = list(
            "remove_button"
          )
        )
      )
    )
  })
  
  ### Gather the current filter selections ####
  calculation_filter_selections <- reactive({
    
    data_definition <- calculation_data()
    
    req(data_definition)
    
    selections <- list()
    
    for (
      filter_definition in
      data_definition$row_filters
    ) {
      
      selections[[
        filter_definition$input_id
      ]] <- input[[
        filter_definition$input_id
      ]]
    }
    
    selections
  })
  
  ### Produce the filtered preview ####
  calculation_filtered_data <- reactive({
    
    data_definition <- calculation_data()
    
    req(data_definition)
    
    filter_card_calculation_data(
      calculation_data = data_definition,
      selections = calculation_filter_selections()
    )
  })
  
  output$calculation_table_preview <- DT::renderDT({
    
    preview_data <- calculation_filtered_data()
    
    DT::datatable(
      preview_data,
      rownames = FALSE,
      selection = "none",
      filter = "none",
      class = "cell-border compact stripe",
      
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        scrollX = TRUE,
        scrollY = "150px",
        scrollCollapse = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  ### Calculate the current value ####
  calculation_current_raw_value <- reactive({
    
    data_definition <- calculation_data()
    filtered_data <- calculation_filtered_data()
    
    req(data_definition)
    
    selected_columns <- input$calculation_pivot_columns
    
    if (is.null(selected_columns)) {
      selected_columns <- character()
    }
    
    calculate_card_value(
      calculation_data = data_definition,
      filtered_data = filtered_data,
      selected_columns = selected_columns
    )
  })
  
  output$calculation_current_value <- renderText({
    
    value <- calculation_current_raw_value()
    
    if (
      length(value) != 1 ||
      is.na(value) ||
      !is.finite(value)
    ) {
      return(
        "No numeric value"
      )
    }
    
    decimal_places <- input$calculation_decimal_places
    
    if (is.null(decimal_places)) {
      decimal_places <- 0
    }
    
    format_card_calculation_value(
      value = value,
      decimal_places = decimal_places,
      comma_separator = isTRUE(
        input$calculation_comma_separator
      )
    )
  })
  
  ### Store the calculation when Done is clicked ####
  observeEvent(
    input$finish_card_calculation,
    {
      card_number <- active_calculation_card()
      data_definition <- calculation_data()
      value <- calculation_current_raw_value()
      
      req(card_number)
      req(data_definition)
      
      if (
        length(value) != 1 ||
        is.na(value) ||
        !is.finite(value)
      ) {
        showNotification(
          paste(
            "The current selections do not produce",
            "a numeric value."
          ),
          type = "error"
        )
        
        return()
      }
      
      decimal_places <- as.integer(
        input$calculation_decimal_places
      )
      
      if (
        is.na(decimal_places) ||
        decimal_places < 0
      ) {
        showNotification(
          "Enter a valid number of decimal places.",
          type = "error"
        )
        
        return()
      }
      
      selected_columns <- input$calculation_pivot_columns
      
      if (
        is.null(selected_columns) ||
        length(selected_columns) == 0
      ) {
        showNotification(
          paste0(
            "Select at least one ",
            data_definition$pivot_label,
            " option."
          ),
          type = "error"
        )
        
        return()
      }
      
      filter_selections <- calculation_filter_selections()
      
      js_filters <- list()
      
      for (
        filter_definition in
        data_definition$row_filters
      ) {
        
        selected_values <- filter_selections[[
          filter_definition$input_id
        ]]
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          js_filters[[
            filter_definition$column
          ]] <- list(
            values = as.character(
              selected_values
            ),
            is_year = isTRUE(
              filter_definition$is_year
            )
          )
        }
      }
      
      stored_calculation <- list(
        matrix = data_definition$matrix,
        filters = filter_selections,
        js_filters = js_filters,
        selected_columns = as.character(
          selected_columns
        ),
        raw_value = value,
        decimal_places = decimal_places,
        comma_separator = isTRUE(
          input$calculation_comma_separator
        )
      )
      
      if (
        identical(
          active_calculation_context(),
          "page"
        )
      ) {
        page_card_calculations[[
          as.character(card_number)
        ]] <- stored_calculation
      } else {
        card_calculations[[
          as.character(card_number)
        ]] <- stored_calculation
      }
      
      display_value <- format_card_calculation_value(
        value = value,
        decimal_places = decimal_places,
        comma_separator = stored_calculation$comma_separator
      )
      
      removeModal()
      
      showNotification(
        paste0(
          "Calculated value stored for card ",
          card_number,
          "."
        ),
        type = "message"
      )
    }
  )
  
  ### Edit information about dashboard ####
  observe({
    
    req(folder())
    
    information_html <- tryCatch(
      read_homepage_information(
        project_root = folder()
      ),
      error = function(error) {
        showNotification(
          paste(
            "Existing dashboard information could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        ""
      }
    )
    
    updateTextAreaInput(
      session = session,
      inputId = "homepage_dashboard_information",
      value = information_html
    )
  })
  
  observeEvent(
    input$save_homepage_dashboard_information,
    {
      
      req(folder())
      
      information_html <- input$homepage_dashboard_information
      
      if (is.null(information_html)) {
        information_html <- ""
      }
      
      tryCatch(
        {
          update_homepage_information(
            project_root = folder(),
            information_html = information_html
          )
          
          # Reload the saved HTML into the textarea so the UI
          # remains aligned with index.html.
          saved_information <- read_homepage_information(
            project_root = folder()
          )
          
          updateTextAreaInput(
            session = session,
            inputId = "homepage_dashboard_information",
            value = saved_information
          )
          
          showNotification(
            "Dashboard information updated.",
            type = "message"
          )
        },
        error = function(error) {
          showNotification(
            paste(
              "Dashboard information could not be updated:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
        }
      )
    }
  )
  
  ## Page design menu ####
  
  ### Page design server state ####
  page_design_version <- reactiveVal(0)
  
  selected_page_design <- reactive({
    req(input$page_design_page)
    
    input$page_design_page
  })
  
  page_card_editor_count <- reactiveVal(0)
  
  page_chart_editor_count <- reactiveVal(0)
  
  page_chart_values <- reactiveVal(
    list()
  )
  
  page_chart_types <- reactiveVal(
    character()
  )
  
  page_chart_matrices <- reactiveVal(
    character()
  )
  
  page_card_values <- reactiveVal(
    list()
  )
  
  page_card_calculations <- reactiveValues()
  
  active_line_chart <- reactiveVal(NULL)
  
  line_chart_data <- reactiveVal(NULL)
  
  page_line_chart_settings <- reactiveValues()
  
  page_bar_chart_settings <- reactiveValues()
  
  active_bar_chart <- reactiveVal(NULL)
  
  bar_chart_data <- reactiveVal(NULL)
  
  page_pie_chart_settings <- reactiveValues()
  
  active_pie_chart <- reactiveVal(NULL)
  
  pie_chart_data <- reactiveVal(NULL)
  
  pie_chart_calculation_data <- reactiveVal(NULL)
  
  page_treemap_chart_settings <- reactiveValues()
  
  active_treemap_chart <- reactiveVal(NULL)
  
  treemap_chart_data <- reactiveVal(NULL)
  
  page_pyramid_chart_settings <- reactiveValues()
  
  active_pyramid_chart <- reactiveVal(NULL)
  
  pyramid_chart_data <- reactiveVal(NULL)
  
  page_table_settings <- reactiveValues()
  
  active_table_chart <- reactiveVal(NULL)
  
  table_chart_data <- reactiveVal(NULL)
  
  page_map_chart_settings <- reactiveValues()
  
  active_map_chart <- reactiveVal(NULL)
  
  map_chart_data <- reactiveVal(NULL)
  
  active_page_card_accordion <- reactiveVal(1L)
  active_page_chart_accordion <- reactiveVal(1L)
  
  #### Active chart accordion ####
  observeEvent(
    input$active_page_chart_accordion_ui,
    {
      
      chart_number <- as.integer(
        input$active_page_chart_accordion_ui
      )
      
      if (
        length(chart_number) != 1 ||
        is.na(chart_number) ||
        chart_number < 1 ||
        chart_number > 3
      ) {
        return()
      }
      
      active_page_chart_accordion(
        chart_number
      )
    },
    ignoreInit = TRUE
  )
  
  table_modal_columns <- reactiveVal(
    list()
  )
  
  line_chart_modal_lines <- reactiveVal(
    list()
  )
  
  active_line_number <- reactiveVal(1L)
  
  ### Populate the page dropdown ####
  observe({
    req(folder())
    
    navigation <- config_file()$navigation
    
    default_hrefs <- c(
      "index.html",
      "page.html",
      "user-notes.html"
    )
    
    custom_pages <- navigation[
      !navigation$href %in% default_hrefs,
      c("href", "text"),
      drop = FALSE
    ]
    
    choices <- stats::setNames(
      custom_pages$href,
      custom_pages$text
    )
    
    current_selection <- isolate(
      input$page_design_page
    )
    
    selected <- if (
      !is.null(current_selection) &&
      current_selection %in% custom_pages$href
    ) {
      current_selection
    } else if (nrow(custom_pages) > 0) {
      custom_pages$href[1]
    } else {
      character()
    }
    
    updateSelectInput(
      session = session,
      inputId = "page_design_page",
      choices = choices,
      selected = selected
    )
  })
  
  ### Render the page design interface ####
  output$page_design_interface <- renderUI({
    
    req(folder())
    
    page_href <- input$page_design_page
    
    if (
      is.null(page_href) ||
      !nzchar(page_href)
    ) {
      return(
        tags$em(
          "Create a dashboard page in Dashboard settings before using Page design."
        )
      )
    }
    
    tagList(
      tags$hr(),
      
      h3("Clear content"),
      
      tags$p(
        paste(
          "Clear the example strapline, page cards",
          "and example JavaScript values."
        )
      ),
      
      actionButton(
        inputId = "clear_page_content",
        label = "Clear content",
        icon = icon("eraser"),
        class = "btn-danger"
      ),
      
      tags$hr(),
      
      h3("Edit strapline"),
      
      tags$p(
        "Enter a short line describing the content of this page."
      ),
      
      textInput(
        inputId = "page_design_strapline",
        label = "Page strapline",
        value = "",
        width = "100%"
      ),
      
      actionButton(
        inputId = "save_page_design_strapline",
        label = "Save strapline",
        icon = icon("save"),
        class = "btn-primary"
      ),
      
      tags$hr(),
      
      h3("Edit cards"),
      
      tags$p(
        paste(
          "Use between four and six cards to communicate",
          "the key messages for this page."
        )
      ),
      
      tags$div(
        style = paste(
          "display: flex;",
          "align-items: flex-end;",
          "gap: 10px;",
          "max-width: 360px;"
        ),
        
        tags$div(
          style = "flex: 1;",
          
          numericInput(
            inputId = "page_design_card_count",
            label = "Number of cards",
            value = 6,
            min = 4,
            max = 6,
            step = 1,
            width = "100%"
          )
        ),
        
        tags$div(
          style = "margin-bottom: 15px;",
          
          actionButton(
            inputId = "save_page_design_card_count",
            label = "Save",
            icon = icon("save"),
            class = "btn-primary"
          )
        )
      ),
      
      tags$div(
        style = "margin-top: 20px;",
        uiOutput("page_card_editors")
      ),
      
      tags$hr(),
      
      h3("Edit charts"),
      
      tags$p(
        paste(
          "Add up to three chart cards to this page.",
          "Each chart can be configured separately below."
        )
      ),
      
      tags$div(
        style = paste(
          "display: flex;",
          "align-items: flex-end;",
          "gap: 10px;",
          "max-width: 360px;"
        ),
        
        tags$div(
          style = "flex: 1;",
          
          numericInput(
            inputId = "page_design_chart_count",
            label = "Number of charts",
            value = page_chart_editor_count(),
            min = 1,
            max = 3,
            step = 1,
            width = "100%"
          )
        ),
        
        tags$div(
          style = "margin-bottom: 15px;",
          
          actionButton(
            inputId = "save_page_design_chart_count",
            label = "Save",
            icon = icon("save"),
            class = "btn-primary"
          )
        )
      ),
      
      tags$div(
        style = "margin-top: 20px;",
        uiOutput("page_chart_editors")
      ),
      
      tags$div(
        style = "margin-top: 20px;",
        uiOutput("page_info_boxes_editor")
      )
    )
  })
  
  ### Load the selected page ####
  observe({
    req(folder())
    req(selected_page_design())
    
    page_design_version()
    
    values <- tryCatch(
      read_page_card_values(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        
        showNotification(
          paste(
            "Existing page card content could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        list()
      }
    )
    
    page_card_values(
      values
    )
    
    page_card_editor_count(
      length(values)
    )
    
    
    
    strapline <- tryCatch(
      read_page_strapline(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        ""
      }
    )
    
    updateTextInput(
      session = session,
      inputId = "page_design_strapline",
      value = strapline
    )
    
    if (length(values) > 0) {
      updateNumericInput(
        session = session,
        inputId = "page_design_card_count",
        value = length(values)
      )
    }
    
    chart_count <- tryCatch(
      count_page_charts(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        showNotification(
          paste(
            "Existing page charts could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        0L
      }
    )
    
    page_chart_editor_count(
      chart_count
    )
    
    updateNumericInput(
      session = session,
      inputId = "page_design_chart_count",
      value = chart_count
    )
    
    chart_values <- tryCatch(
      read_page_chart_titles(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        
        showNotification(
          paste(
            "Existing chart titles could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        list()
      }
    )
    
    page_chart_values(
      chart_values
    )
    
    chart_types <- tryCatch(
      read_page_chart_types(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        showNotification(
          paste(
            "Existing chart types could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        character()
      }
    )
    
    page_chart_types(
      chart_types
    )
    
    chart_matrices <- tryCatch(
      read_page_chart_matrices(
        project_root = folder(),
        page_href = selected_page_design()
      ),
      error = function(error) {
        
        showNotification(
          paste(
            "Existing chart datasets could not be read:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
        
        character()
      }
    )
    
    page_chart_matrices(
      chart_matrices
    )
  })
  
  ### Clear and strapline observers ####
  observeEvent(input$clear_page_content, {
    
    req(selected_page_design())
    
    showModal(
      modalDialog(
        title = "Clear page content",
        
        tags$p(
          paste(
            "This will clear the page strapline, headline cards,",
            "chart cards and their generated JavaScript."
          )
        ),
        
        tags$p(
          tags$strong(
            "Use Git to restore the previous content if required."
          )
        ),
        
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            inputId = "confirm_clear_page_content",
            label = "Clear content",
            icon = icon("eraser"),
            class = "btn-danger"
          )
        ),
        
        easyClose = FALSE
      )
    )
  })
  
  
  observeEvent(input$confirm_clear_page_content, {
    
    req(folder())
    req(selected_page_design())
    
    tryCatch(
      {
        clear_page_design_files(
          project_root = folder(),
          page_href = selected_page_design()
        )
        
        for (card_number in seq_len(6)) {
          page_card_calculations[[
            as.character(card_number)
          ]] <- NULL
        }
        
        updateTextInput(
          session = session,
          inputId = "page_design_strapline",
          value = ""
        )
        
        page_design_version(
          page_design_version() + 1
        )
        
        removeModal()
        
        showNotification(
          "Page content cleared.",
          type = "message"
        )
      },
      error = function(error) {
        
        showNotification(
          paste(
            "Page content could not be cleared:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  
  observeEvent(input$save_page_design_strapline, {
    
    req(folder())
    req(selected_page_design())
    
    tryCatch(
      {
        update_page_strapline(
          project_root = folder(),
          page_href = selected_page_design(),
          strapline = input$page_design_strapline
        )
        
        showNotification(
          "Page strapline updated.",
          type = "message"
        )
      },
      error = function(error) {
        
        showNotification(
          paste(
            "Page strapline could not be updated:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  ### Save card count ####
  observeEvent(input$save_page_design_card_count, {
    
    req(folder())
    req(selected_page_design())
    
    requested_count <- as.integer(
      input$page_design_card_count
    )
    
    if (
      is.na(requested_count) ||
      requested_count < 4 ||
      requested_count > 6
    ) {
      showNotification(
        "Choose between 4 and 6 cards.",
        type = "error"
      )
      
      return()
    }
    
    tryCatch(
      {
        update_page_card_count(
          project_root = folder(),
          page_href = selected_page_design(),
          card_count = requested_count
        )
        
        page_design_version(
          page_design_version() + 1
        )
        
        showNotification(
          paste0(
            "Page updated to ",
            requested_count,
            " cards."
          ),
          type = "message"
        )
      },
      error = function(error) {
        
        showNotification(
          paste(
            "The page cards could not be updated:",
            conditionMessage(error)
          ),
          type = "error",
          duration = NULL
        )
      }
    )
  })
  
  ### Page card accordions ####
  page_card_ui_state <- new.env(
    parent = emptyenv()
  )
  
  page_card_ui_state$page <- NULL
  
  output$page_card_editors <- renderUI({
    
    current_page <- selected_page_design()
    
    req(current_page)
    
    card_count <- page_card_editor_count()
    
    if (card_count < 1) {
      page_card_ui_state$page <- current_page
      
      return(
        tags$em(
          "No page cards were found."
        )
      )
    }
    
    values <- page_card_values()
    
    preserve_live_values <- identical(
      page_card_ui_state$page,
      current_page
    )
    
    accordion_id <- "page-card-accordion"
    
    ui <- tags$div(
      id = accordion_id,
      class = "panel-group",
      role = "tablist",
      
      lapply(
        seq_len(card_count),
        function(card_number) {
          
          current <- if (
            card_number <= length(values)
          ) {
            values[[card_number]]
          } else {
            list(
              top_line = "",
              value = "",
              unit = "",
              bottom_line = "",
              background = "blue"
            )
          }
          
          pending <- page_card_calculations[[
            as.character(card_number)
          ]]
          
          if (!is.null(pending)) {
            current$value <- format_card_calculation_value(
              value = pending$raw_value,
              decimal_places = pending$decimal_places,
              comma_separator = pending$comma_separator
            )
          }
          
          #
          # Preserve unsaved editor values only when this
          # accordion is rebuilding for the same page.
          #
          if (preserve_live_values) {
            
            live_top_line <- isolate(
              input[[
                paste0(
                  "page_card_",
                  card_number,
                  "_top_line"
                )
              ]]
            )
            
            if (!is.null(live_top_line)) {
              current$top_line <- live_top_line
            }
            
            live_unit <- isolate(
              input[[
                paste0(
                  "page_card_",
                  card_number,
                  "_unit"
                )
              ]]
            )
            
            if (!is.null(live_unit)) {
              current$unit <- live_unit
            }
            
            live_bottom_line <- isolate(
              input[[
                paste0(
                  "page_card_",
                  card_number,
                  "_bottom_line"
                )
              ]]
            )
            
            if (!is.null(live_bottom_line)) {
              current$bottom_line <- live_bottom_line
            }
            
            live_background <- isolate(
              input[[
                paste0(
                  "page_card_",
                  card_number,
                  "_background"
                )
              ]]
            )
            
            if (!is.null(live_background)) {
              current$background <- live_background
            }
          }
          
          collapse_id <- paste0(
            "page-card-collapse-",
            card_number
          )
          
          is_open <- card_number == active_page_card_accordion()
          
          tags$div(
            class = "panel panel-default",
            
            tags$div(
              class = "panel-heading",
              
              tags$h4(
                class = "panel-title",
                
                tags$a(
                  class = if (is_open) "" else "collapsed",
                  href = "javascript:void(0);",
                  `data-toggle` = "collapse",
                  `data-parent` = paste0(
                    "#",
                    accordion_id
                  ),
                  `data-target` = paste0(
                    "#",
                    collapse_id
                  ),
                  
                  paste(
                    "Card",
                    card_number
                  ),
                  
                  tags$span(
                    class = "pull-right",
                    icon("chevron-down")
                  )
                )
              )
            ),
            
            tags$div(
              id = collapse_id,
              class = paste(
                "panel-collapse collapse",
                if (is_open) "in" else ""
              ),
              
              tags$div(
                class = "panel-body",
                
                tags$div(
                  class = "alert alert-info",
                  
                  tags$p(
                    paste(
                      "Use these fields to construct a short,",
                      "user-friendly sentence communicating one key message."
                    )
                  ),
                  
                  tags$p(
                    style = "margin-bottom: 0;",
                    
                    "Dynamic year tags: ",
                    tags$code("<<latest-year>>"),
                    ", ",
                    tags$code("<<last-year>>"),
                    " and ",
                    tags$code("<<first-year>>"),
                    "."
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "page_card_",
                    card_number,
                    "_top_line"
                  ),
                  label = "Top line",
                  value = current$top_line,
                  width = "100%"
                ),
                
                tags$div(
                  style = paste(
                    "display: flex;",
                    "align-items: flex-end;",
                    "gap: 12px;"
                  ),
                  
                  tags$div(
                    style = "flex: 2;",
                    
                    tags$div(
                      class = "form-group",
                      
                      tags$label("Value"),
                      
                      tags$div(
                        class = "input-group",
                        
                        tags$input(
                          id = paste0(
                            "page_card_",
                            card_number,
                            "_value"
                          ),
                          type = "text",
                          class = "form-control",
                          value = current$value,
                          readonly = "readonly",
                          placeholder = "No value calculated"
                        ),
                        
                        tags$span(
                          class = "input-group-btn",
                          
                          actionButton(
                            inputId = paste0(
                              "calculate_page_card_",
                              card_number
                            ),
                            label = "Calculate",
                            icon = icon("calculator"),
                            class = "btn-default"
                          )
                        )
                      )
                    )
                  ),
                  
                  tags$div(
                    style = "flex: 1;",
                    
                    textInput(
                      inputId = paste0(
                        "page_card_",
                        card_number,
                        "_unit"
                      ),
                      label = "Unit",
                      value = current$unit,
                      width = "100%"
                    )
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "page_card_",
                    card_number,
                    "_bottom_line"
                  ),
                  label = "Bottom line",
                  value = current$bottom_line,
                  width = "100%"
                ),
                
                selectInput(
                  inputId = paste0(
                    "page_card_",
                    card_number,
                    "_background"
                  ),
                  label = "Background",
                  choices = c(
                    "Blue" = "blue",
                    "Navy" = "navy"
                  ),
                  selected = current$background,
                  width = "100%"
                ),
                
                actionButton(
                  inputId = paste0(
                    "save_page_card_",
                    card_number
                  ),
                  label = "Save card changes",
                  icon = icon("save"),
                  class = "btn-primary"
                )
              )
            )
          )
        }
      )
    )
    
    page_card_ui_state$page <- current_page
    
    ui
  })
  
  lapply(
    seq_len(6),
    function(card_number) {
      
      local({
        
        current_card <- card_number
        
        observeEvent(
          input[[
            paste0(
              "save_page_card_",
              current_card
            )
          ]],
          {
            req(folder())
            req(selected_page_design())
            
            if (
              current_card >
              page_card_editor_count()
            ) {
              return()
            }
            
            stored_calculation <- page_card_calculations[[
              as.character(current_card)
            ]]
            
            if (is.null(stored_calculation)) {
              showNotification(
                paste0(
                  "Calculate a value for card ",
                  current_card,
                  " before saving."
                ),
                type = "error"
              )
              
              return()
            }
            
            #
            # Determine whether this card's matrix needs
            # its own dynamic year variables.
            #
            matrix <- stored_calculation$matrix
            
            paths <- page_design_paths(
              folder(),
              selected_page_design()
            )
            
            js_lines <- readLines(
              paths$js,
              warn = FALSE,
              encoding = "UTF-8"
            )
            
            needs_own_years <- matrix_needs_own_year_variables(
              project_root = folder(),
              matrix = matrix,
              js_lines = js_lines
            )
            
            year_prefix <- if (
              isTRUE(needs_own_years)
            ) {
              matrix
            } else {
              NULL
            }
            
            top_line <- input[[
              paste0(
                "page_card_",
                current_card,
                "_top_line"
              )
            ]]
            
            unit <- input[[
              paste0(
                "page_card_",
                current_card,
                "_unit"
              )
            ]]
            
            bottom_line <- input[[
              paste0(
                "page_card_",
                current_card,
                "_bottom_line"
              )
            ]]
            
            background <- input[[
              paste0(
                "page_card_",
                current_card,
                "_background"
              )
            ]]
            
            tryCatch(
              {
                
                update_page_card_body(
                  project_root = folder(),
                  page_href = selected_page_design(),
                  card_number = current_card,
                  top_line = top_line,
                  unit = unit,
                  bottom_line = bottom_line,
                  background = background,
                  year_prefix = year_prefix
                )
                
                update_page_card_value_js(
                  project_root = folder(),
                  page_href = selected_page_design(),
                  card_number = current_card,
                  calculation = stored_calculation,
                  year_prefix = year_prefix,
                  use_matrix_years = needs_own_years
                )
                
                page_card_values(
                  read_page_card_values(
                    project_root = folder(),
                    page_href = selected_page_design()
                  )
                )
                
                showNotification(
                  paste0(
                    "Page card ",
                    current_card,
                    " updated."
                  ),
                  type = "message"
                )
              },
              error = function(error) {
                showNotification(
                  paste(
                    "Page card could not be updated:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
              }
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render the chart accordions ####
  output$page_chart_editors <- renderUI({
    
    req(selected_page_design())
    
    chart_count <- page_chart_editor_count()
    
    chart_values <- page_chart_values()
    
    chart_types <- page_chart_types()
    
    chart_matrices <- page_chart_matrices()
    
    files <- loaded_table_files()
    metadata <- loaded_table_metadata()
    
    matrix_codes <- tools::file_path_sans_ext(
      basename(files)
    )
    
    matrix_labels <- vapply(
      matrix_codes,
      function(matrix) {
        
        table_metadata <- metadata[[matrix]]
        
        label <- if (
          !is.null(table_metadata) &&
          !is.null(table_metadata$label) &&
          length(table_metadata$label) > 0 &&
          nzchar(as.character(table_metadata$label)[1])
        ) {
          as.character(table_metadata$label)[1]
        } else {
          matrix
        }
        
        paste0(
          label,
          " (",
          matrix,
          ")"
        )
      },
      character(1)
    )
    
    matrix_choices <- c(
      "Select data" = "",
      stats::setNames(
        matrix_codes,
        matrix_labels
      )
    )
    
    if (
      length(chart_count) != 1 ||
      is.na(chart_count) ||
      chart_count < 1
    ) {
      return(
        tags$em(
          "No charts have been added to this page."
        )
      )
    }
    
    #
    # Build a complete vector of the chart types currently
    # selected on the page.
    #
    # Prefer the live Shiny input value where available.
    # Otherwise fall back to the chart type read from the
    # existing page JavaScript.
    #
    current_types <- vapply(
      seq_len(chart_count),
      function(chart_number) {
        
        input_id <- paste0(
          "page_chart_",
          chart_number,
          "_type"
        )
        
        live_value <- input[[input_id]]
        
        if (
          !is.null(live_value) &&
          length(live_value) > 0 &&
          !is.na(live_value[[1]])
        ) {
          return(
            as.character(
              live_value[[1]]
            )
          )
        }
        
        if (
          chart_number <= length(chart_types)
        ) {
          
          stored_value <-
            chart_types[[chart_number]]
          
          if (
            !is.null(stored_value) &&
            length(stored_value) > 0 &&
            !is.na(stored_value[[1]])
          ) {
            return(
              as.character(
                stored_value[[1]]
              )
            )
          }
        }
        
        ""
      },
      character(1)
    )
    
    accordion_id <- "page-chart-accordion"
    
    tags$div(
      id = accordion_id,
      class = "panel-group",
      role = "tablist",
      
      lapply(
        seq_len(chart_count),
        function(chart_number) {
          
          #
          # Current chart title
          #
          current_title <- if (
            chart_number <= length(chart_values)
          ) {
            chart_values[[chart_number]]
          } else {
            ""
          }
          
          if (
            is.null(current_title) ||
            length(current_title) == 0
          ) {
            current_title <- ""
          }
          
          current_title <- as.character(
            current_title
          )[1]
          
          #
          # Current chart type
          #
          current_type <- current_types[[
            chart_number
          ]]
          
          if (
            is.null(current_type) ||
            length(current_type) == 0 ||
            is.na(current_type)
          ) {
            current_type <- ""
          }
          
          #
          # Current matrix
          #
          current_matrix <- if (
            chart_number <= length(chart_matrices)
          ) {
            chart_matrices[[chart_number]]
          } else {
            ""
          }
          
          if (
            is.null(current_matrix) ||
            length(current_matrix) == 0 ||
            is.na(current_matrix)
          ) {
            current_matrix <- ""
          }
          
          current_matrix <- as.character(
            current_matrix
          )[1]
          
          #
          # Restrict chart type choices for this card.
          #
          # In particular:
          #
          #   - only one map can be present on a page
          #   - maps are unavailable when there are three charts
          #
          available_chart_types <-
            page_chart_type_choices_for(
              chart_number = chart_number,
              current_types = current_types,
              number_of_charts = chart_count
            )
          
          #
          # If this chart is already a map, preserve Map in its
          # own selector even while it is unavailable elsewhere.
          #
          # page_chart_type_choices_for() should normally already
          # do this, but this protects existing pages from losing
          # their selected value.
          #
          if (
            identical(
              current_type,
              "map"
            ) &&
            !"map" %in%
            unname(
              available_chart_types
            )
          ) {
            
            available_chart_types <- c(
              available_chart_types,
              "Map" = "map"
            )
          }
          
          collapse_id <- paste0(
            "page-chart-collapse-",
            chart_number
          )
          
          heading_id <- paste0(
            "page-chart-heading-",
            chart_number
          )
          
          is_open <- chart_number == active_page_chart_accordion()
          
          tags$div(
            class = "panel panel-default",
            
            tags$div(
              id = heading_id,
              class = "panel-heading",
              role = "tab",
              
              tags$h4(
                class = "panel-title",
                
                tags$a(
                  class = if (is_open) {
                    ""
                  } else {
                    "collapsed"
                  },
                  
                  href = "javascript:void(0);",
                  
                  onclick = paste0(
                    "Shiny.setInputValue(",
                    "'active_page_chart_accordion_ui', ",
                    chart_number,
                    ", {priority: 'event'}",
                    ");"
                  ),
                  
                  `data-toggle` = "collapse",
                  
                  `data-parent` = paste0(
                    "#",
                    accordion_id
                  ),
                  
                  `data-target` = paste0(
                    "#",
                    collapse_id
                  ),
                  
                  `aria-expanded` = if (is_open) {
                    "true"
                  } else {
                    "false"
                  },
                  
                  `aria-controls` = collapse_id,
                  
                  paste(
                    "Chart",
                    chart_number
                  ),
                  
                  tags$span(
                    class = "pull-right",
                    icon("chevron-down")
                  )
                )
              )
            ),
            
            tags$div(
              id = collapse_id,
              
              class = paste(
                "panel-collapse collapse",
                if (is_open) {
                  "in"
                } else {
                  ""
                }
              ),
              
              role = "tabpanel",
              
              `aria-labelledby` = heading_id,
              
              tags$div(
                class = "panel-body",
                
                tags$div(
                  class = "alert alert-info",
                  
                  tags$p(
                    style = "margin-bottom: 0;",
                    
                    paste(
                      "Configure the chart title, type and data.",
                      "Use the chart-specific options below",
                      "to configure the visualisation."
                    )
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "page_chart_",
                    chart_number,
                    "_title"
                  ),
                  label = "Chart title",
                  value = current_title,
                  width = "100%",
                  placeholder = "Enter a clear chart title"
                ),
                
                tags$small(
                  class = "help-block",
                  style = "margin-top: -8px;",
                  
                  "Dynamic year tags: ",
                  tags$code("<<latest-year>>"),
                  ", ",
                  tags$code("<<last-year>>"),
                  " and ",
                  tags$code("<<first-year>>"),
                  "."
                ),
                
                selectInput(
                  inputId = paste0(
                    "page_chart_",
                    chart_number,
                    "_type"
                  ),
                  label = "Chart type",
                  choices = c(
                    "Select a chart type" = "",
                    available_chart_types
                  ),
                  selected = current_type,
                  width = "100%"
                ),
                
                if (
                  chart_count >= 3 &&
                  !identical(
                    current_type,
                    "map"
                  )
                ) {
                  tags$small(
                    class = "help-block",
                    "Maps are available on pages with one or two chart cards."
                  )
                },
                
                selectInput(
                  inputId = paste0(
                    "page_chart_",
                    chart_number,
                    "_matrix"
                  ),
                  label = "Data Portal table",
                  choices = matrix_choices,
                  selected = current_matrix,
                  width = "100%"
                ),
                
                tags$div(
                  style = "margin-top: 15px;",
                  
                  uiOutput(
                    paste0(
                      "page_chart_",
                      chart_number,
                      "_type_options"
                    )
                  )
                ),
                
                actionButton(
                  inputId = paste0(
                    "save_page_chart_",
                    chart_number
                  ),
                  label = "Save chart changes",
                  icon = icon("save"),
                  class = "btn-primary"
                )
              )
            )
          )
        }
      )
    )
  })
  
  ### Add chart-title save observers ####
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "save_page_chart_",
              current_chart
            )
          ]],
          {
            req(folder())
            req(selected_page_design())
            
            if (
              current_chart >
              page_chart_editor_count()
            ) {
              return()
            }
            
            chart_title <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_title"
              )
            ]]
            
            if (is.null(chart_title)) {
              chart_title <- ""
            }
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            if (is.null(chart_type)) {
              chart_type <- ""
            }
            
            #
            # By default chart titles use the global
            # latest-year / last-year / first-year spans.
            #
            # Chart types using a matrix with a different
            # year range can override this below.
            #
            year_prefix <- NULL
            
            if (chart_type == "line") {
              line_settings <- page_line_chart_settings[[
                as.character(current_chart)
              ]]
              
              if (is.null(line_settings)) {
                showNotification(
                  paste0(
                    "Configure the lines for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              year_mode <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_year_mode"
                )
              ]]
              
              recent_years <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_recent_years"
                )
              ]]
              
              unit <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_unit"
                )
              ]]
              
              if (is.null(unit)) {
                unit <- ""
              }
              
              dp <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_dp"
                )
              ]]
              
              comma_separator <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_comma_separator"
                )
              ]]
              
              show_points <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_show_points"
                )
              ]]
              
              if (is.null(show_points)) {
                show_points <- TRUE
              }
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = line_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                line_settings$matrix
              } else {
                NULL
              }
              
              line_chart_js <- build_page_line_chart_js(
                chart_number = current_chart,
                matrix = line_settings$matrix,
                year_column = line_settings$year_column,
                pivot_label = line_settings$pivot_label,
                year_mode = year_mode,
                recent_years = recent_years,
                lines = line_settings$lines,
                unit = unit,
                dp = dp,
                comma_separator = comma_separator,
                show_points = show_points,
                year_prefix = year_prefix
              )
              
              line_settings$year_mode <- year_mode
              line_settings$recent_years <- as.integer(recent_years)
              line_settings$unit <- unit
              line_settings$show_points <- show_points
              
              page_line_chart_settings[[
                as.character(current_chart)
              ]] <- line_settings
            }
            
            if (chart_type == "bar") {
              
              bar_settings <- page_bar_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
              
              if (
                is.null(bar_settings) ||
                !isTRUE(bar_settings$configured)
              ) {
                showNotification(
                  paste0(
                    "Configure the bar data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              #
              # Refresh presentation settings from the accordion.
              #
              bar_settings$label_format <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_bar_label_format"
                )
              ]]
              
              bar_settings$stacked <- isTRUE(
                input[[
                  paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_stacked"
                  )
                ]]
              )
              
              bar_settings$align <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_bar_align"
                )
              ]]
              
              bar_settings$y_label <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_bar_y_label"
                )
              ]]
              
              page_bar_chart_settings[[
                as.character(
                  current_chart
                )
              ]] <- bar_settings
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = bar_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                bar_settings$matrix
              } else {
                NULL
              }
              
              bar_chart_js <- build_page_bar_chart_js(
                chart_number = current_chart,
                matrix = bar_settings$matrix,
                settings = bar_settings,
                year_prefix = year_prefix
              )
            }
            
            if (chart_type == "pie") {
              
              pie_settings <- page_pie_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
              
              if (
                is.null(pie_settings) ||
                !isTRUE(
                  pie_settings$configured
                )
              ) {
                
                showNotification(
                  paste0(
                    "Configure the pie data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              pie_type <- input[[
                paste0(
                  "page_chart_",
                  current_chart,
                  "_pie_type"
                )
              ]]
              
              if (
                is.null(pie_type) ||
                !pie_type %in% c(
                  "pie",
                  "doughnut"
                )
              ) {
                pie_type <- "pie"
              }
              
              pie_settings$type <-
                pie_type
              
              page_pie_chart_settings[[
                as.character(
                  current_chart
                )
              ]] <- pie_settings
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = pie_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                pie_settings$matrix
              } else {
                NULL
              }
              
              pie_chart_js <- build_page_pie_chart_js(
                chart_number = current_chart,
                matrix = pie_settings$matrix,
                settings = pie_settings,
                unit = pie_settings$unit,
                dp = pie_settings$dp,
                comma_separator = pie_settings$comma_separator,
                year_prefix = year_prefix
              )
            }
            
            if (chart_type == "treemap") {
              
              treemap_settings <-
                page_treemap_chart_settings[[
                  as.character(
                    current_chart
                  )
                ]]
              
              if (
                is.null(treemap_settings) ||
                !isTRUE(
                  treemap_settings$configured
                )
              ) {
                
                showNotification(
                  paste0(
                    "Configure the treemap data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = treemap_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                treemap_settings$matrix
              } else {
                NULL
              }
              
              treemap_chart_js <-
                build_page_treemap_chart_js(
                  chart_number = current_chart,
                  matrix = treemap_settings$matrix,
                  settings = treemap_settings,
                  unit = treemap_settings$unit,
                  dp = treemap_settings$dp,
                  comma_separator = treemap_settings$comma_separator,
                  year_prefix = year_prefix
                )
            }
            
            if (chart_type == "pyramid") {
              
              pyramid_settings <-
                page_pyramid_chart_settings[[
                  as.character(
                    current_chart
                  )
                ]]
              
              if (
                is.null(pyramid_settings) ||
                !isTRUE(
                  pyramid_settings$configured
                )
              ) {
                
                showNotification(
                  paste0(
                    "Configure the population pyramid data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              #
              # Read the selected matrix so the actual TLIST
              # variable name can be identified.
              #
              calculation_data <- read_card_calculation_data(
                project_root = folder(),
                matrix = pyramid_settings$matrix
              )
              
              #
              # Find the year variable from the matrix metadata.
              #
              # This may be called "Year", "Census year",
              # "Financial year", etc.
              #
              year_definitions <- Filter(
                function(filter_definition) {
                  isTRUE(
                    filter_definition$is_year
                  )
                },
                calculation_data$row_filters
              )
              
              if (length(year_definitions) > 0) {
                
                pyramid_settings$year_column <-
                  year_definitions[[1]]$column
                
              } else {
                
                #
                # Fall back to matrix_year_values() for datasets
                # where the year variable was not included in
                # row_filters, for example where only one year
                # exists in the CSV.
                #
                year_values <- matrix_year_values(
                  calculation_data
                )
                
                if (
                  is.null(year_values) ||
                  is.null(year_values$column) ||
                  !nzchar(
                    as.character(
                      year_values$column
                    )[1]
                  )
                ) {
                  
                  showNotification(
                    paste0(
                      "Could not identify the year variable for ",
                      pyramid_settings$matrix,
                      "."
                    ),
                    type = "error"
                  )
                  
                  return()
                }
                
                pyramid_settings$year_column <-
                  as.character(
                    year_values$column
                  )[1]
              }
              
              #
              # Store the corrected year column back in the
              # reactive settings object.
              #
              page_pyramid_chart_settings[[
                as.character(
                  current_chart
                )
              ]] <- pyramid_settings
              
              #
              # Read the current page JavaScript so we can
              # determine whether this matrix needs its own
              # year variables.
              #
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = pyramid_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                pyramid_settings$matrix
              } else {
                NULL
              }
              
              #
              # Build the Pyramid JavaScript using the actual
              # TLIST variable name and, where necessary,
              # matrix-specific dynamic year variables.
              #
              pyramid_chart_js <- build_page_pyramid_chart_js(
                chart_number = current_chart,
                matrix = pyramid_settings$matrix,
                settings = pyramid_settings,
                year_prefix = year_prefix
              )
            }
            
            if (chart_type == "table") {
              
              table_settings <-
                page_table_settings[[
                  as.character(
                    current_chart
                  )
                ]]
              
              if (
                is.null(table_settings) ||
                !isTRUE(
                  table_settings$configured
                )
              ) {
                
                showNotification(
                  paste0(
                    "Configure the table data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = table_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                table_settings$matrix
              } else {
                NULL
              }
              
              table_js <- build_page_table_js(
                chart_number = current_chart,
                matrix = table_settings$matrix,
                settings = table_settings,
                year_prefix = year_prefix
              )
            }
            
            if (chart_type == "map") {
              
              map_settings <-
                page_map_chart_settings[[
                  as.character(
                    current_chart
                  )
                ]]
              
              if (
                is.null(map_settings) ||
                !isTRUE(
                  map_settings$configured
                )
              ) {
                
                showNotification(
                  paste0(
                    "Configure the map data for chart ",
                    current_chart,
                    " before saving."
                  ),
                  type = "error"
                )
                
                return()
              }
              
              #
              # Server-side protection: only one map per page.
              #
              chart_count <- page_chart_editor_count()
              
              current_types <- vapply(
                seq_len(chart_count),
                function(i) {
                  
                  value <- input[[
                    paste0(
                      "page_chart_",
                      i,
                      "_type"
                    )
                  ]]
                  
                  if (
                    is.null(value) ||
                    length(value) == 0 ||
                    is.na(value[[1]])
                  ) {
                    ""
                  } else {
                    as.character(
                      value[[1]]
                    )
                  }
                },
                character(1)
              )
              
              other_map_charts <- setdiff(
                which(current_types == "map"),
                current_chart
              )
              
              if (length(other_map_charts) > 0) {
                
                showNotification(
                  "Only one map can be added to a page.",
                  type = "error"
                )
                
                return()
              }
              
              if (chart_count >= 3) {
                
                showNotification(
                  "Maps can only be used on pages with one or two chart cards.",
                  type = "error"
                )
                
                return()
              }
              
              paths <- page_design_paths(
                folder(),
                selected_page_design()
              )
              
              js_lines <- readLines(
                paths$js,
                warn = FALSE,
                encoding = "UTF-8"
              )
              
              needs_own_years <- matrix_needs_own_year_variables(
                project_root = folder(),
                matrix = map_settings$matrix,
                js_lines = js_lines
              )
              
              year_prefix <- if (
                isTRUE(needs_own_years)
              ) {
                map_settings$matrix
              } else {
                NULL
              }
              
              map_chart_js <- build_page_map_chart_js(
                chart_number = current_chart,
                matrix = map_settings$matrix,
                settings = map_settings,
                year_prefix = year_prefix
              )
            }
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            if (is.null(matrix)) {
              matrix <- ""
            }
            
            tryCatch(
              {
                update_page_chart_title(
                  project_root = folder(),
                  page_href = selected_page_design(),
                  chart_number = current_chart,
                  chart_title = chart_title,
                  year_prefix = year_prefix
                )
                
                update_page_chart_type(
                  project_root = folder(),
                  page_href = selected_page_design(),
                  chart_number = current_chart,
                  chart_type = chart_type
                )
                
                update_page_chart_matrix(
                  project_root = folder(),
                  page_href = selected_page_design(),
                  chart_number = current_chart,
                  matrix = matrix
                )
                
                
                
                if (chart_type == "line") {
                  
                  update_page_chart_canvas_html(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    canvas_prefix = "line"
                  )
                  
                  update_page_line_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = line_settings$matrix,
                    line_chart_js = line_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "bar") {
                  
                  update_page_chart_canvas_html(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    canvas_prefix = "bar"
                  )
                  
                  update_page_bar_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = bar_settings$matrix,
                    bar_chart_js = bar_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "pie") {
                  
                  update_page_chart_canvas_html(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    canvas_prefix = "pie"
                  )
                  
                  update_page_pie_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = pie_settings$matrix,
                    pie_chart_js = pie_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "treemap") {
                  
                  update_page_chart_canvas_html(
                    project_root = folder(),
                    page_href =
                      selected_page_design(),
                    chart_number =
                      current_chart,
                    canvas_prefix =
                      "treemap"
                  )
                  
                  update_page_treemap_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = treemap_settings$matrix,
                    treemap_chart_js = treemap_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "pyramid") {
                  
                  update_page_chart_canvas_html(
                    project_root = folder(),
                    page_href =
                      selected_page_design(),
                    chart_number =
                      current_chart,
                    canvas_prefix =
                      "pyramid"
                  )
                  
                  update_page_pyramid_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = pyramid_settings$matrix,
                    pyramid_chart_js = pyramid_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "table") {
                  
                  update_page_table_html(
                    project_root = folder(),
                    page_href =
                      selected_page_design(),
                    chart_number =
                      current_chart
                  )
                  
                  update_page_table_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = table_settings$matrix,
                    table_js = table_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                if (chart_type == "map") {
                  
                  update_page_map_html(
                    project_root = folder(),
                    page_href =
                      selected_page_design(),
                    chart_number =
                      current_chart
                  )
                  
                  update_page_map_chart_js(
                    project_root = folder(),
                    page_href = selected_page_design(),
                    chart_number = current_chart,
                    matrix = map_settings$matrix,
                    map_chart_js = map_chart_js,
                    use_matrix_years = needs_own_years
                  )
                }
                
                refreshed_titles <- read_page_chart_titles(
                  project_root = folder(),
                  page_href = selected_page_design()
                )
                
                page_chart_values(
                  refreshed_titles
                )
                
                page_chart_types(
                  read_page_chart_types(
                    project_root = folder(),
                    page_href = selected_page_design()
                  )
                )
                
                page_chart_matrices(
                  read_page_chart_matrices(
                    project_root = folder(),
                    page_href = selected_page_design()
                  )
                )
                
                showNotification(
                  paste0(
                    "Chart ",
                    current_chart,
                    " updated."
                  ),
                  type = "message"
                )
              },
              error = function(error) {
                showNotification(
                  paste(
                    "Chart could not be updated:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
              }
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Connect the configure lines buttons ####
  lapply(
    seq_len(3),
    function(chart_number) {
      local({
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_lines_",
              current_chart
            )
          ]],
          {
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(identical(chart_type, "line"))
            
            result <- tryCatch(
              find_line_chart_year_definition(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                showNotification(
                  paste(
                    "The line chart data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(result)
            
            active_line_chart(
              current_chart
            )
            
            line_chart_data(
              result
            )
            
            existing_settings <- page_line_chart_settings[[
              as.character(current_chart)
            ]]
            
            existing_lines <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$lines)
            ) {
              existing_settings$lines
            } else {
              list()
            }
            
            if (length(existing_lines) == 0) {
              existing_lines <- list(
                list(
                  label = "",
                  filters = list(),
                  column = ""
                )
              )
            }
            
            line_chart_modal_lines(
              existing_lines
            )
            
            active_line_number(1L)
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure lines for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the value columns to display as lines.",
                    "Use the filters to restrict the rows included",
                    "in every selected line."
                  )
                ),
                
                uiOutput("line_chart_line_editor_ui"),
                
                footer = tagList(
                  modalButton("Cancel"),
                  
                  actionButton(
                    inputId = "finish_line_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  
  ### Connect the configure bar chart buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_bar_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "bar"
              )
            )
            
            series_source <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_bar_series_source"
              )
            ]]
            
            if (
              is.null(series_source) ||
              !series_source %in% c(
                "value_columns",
                "category_values"
              )
            ) {
              series_source <- "value_columns"
            }
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The bar chart data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_bar_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
            
            #
            # If the matrix or series mode has changed, do not
            # try to restore an incompatible old configuration.
            #
            if (
              !is.null(existing_settings) &&
              (
                !identical(
                  existing_settings$matrix,
                  matrix
                ) ||
                !identical(
                  existing_settings$series_source,
                  series_source
                )
              )
            ) {
              existing_settings <- NULL
            }
            
            active_bar_chart(
              current_chart
            )
            
            bar_chart_data(
              list(
                calculation_data =
                  calculation_data,
                series_source =
                  series_source,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure bar data for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the category axis, the values used",
                    "to create the bar series, and any additional",
                    "filters required for the chart."
                  )
                ),
                
                uiOutput(
                  "bar_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_bar_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  
  ### Render bar chart configuration modal ####
  
  output$bar_chart_configuration_ui <- renderUI({
    
    modal_data <- bar_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    series_source <-
      modal_data$series_source
    
    existing_settings <-
      modal_data$existing_settings
    
    row_filters <-
      calculation_data$row_filters
    
    #
    # Variables available for the category axis.
    #
    row_variable_names <- vapply(
      row_filters,
      function(filter_definition) {
        filter_definition$column
      },
      character(1)
    )
    
    category_choices <- stats::setNames(
      row_variable_names,
      row_variable_names
    )
    
    existing_category <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$categories) &&
      existing_settings$categories %in%
      row_variable_names
    ) {
      existing_settings$categories
    } else {
      ""
    }
    
    selected_category <- input$bar_chart_categories
    
    if (
      is.null(selected_category) ||
      !selected_category %in%
      row_variable_names
    ) {
      selected_category <-
        existing_category
    }
    
    #
    # Find metadata for the currently selected category.
    #
    category_definition <- NULL
    
    if (nzchar(selected_category)) {
      
      matching_category <- Filter(
        function(filter_definition) {
          identical(
            filter_definition$column,
            selected_category
          )
        },
        row_filters
      )
      
      if (length(matching_category) == 1) {
        category_definition <-
          matching_category[[1]]
      }
    }
    
    category_value_choices <- if (
      !is.null(category_definition)
    ) {
      category_definition$choices
    } else {
      character()
    }
    
    existing_category_values <- if (
      !is.null(existing_settings) &&
      !is.null(
        existing_settings$category_values
      )
    ) {
      existing_settings$category_values
    } else {
      character()
    }
    
    #
    # Category-values mode also needs a variable whose
    # values become separate bar series.
    #
    available_bar_variables <-
      setdiff(
        row_variable_names,
        selected_category
      )
    
    existing_bars <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$bars) &&
      existing_settings$bars %in%
      available_bar_variables
    ) {
      existing_settings$bars
    } else {
      ""
    }
    
    selected_bars <- input$bar_chart_bars
    
    if (
      is.null(selected_bars) ||
      !selected_bars %in%
      available_bar_variables
    ) {
      selected_bars <- existing_bars
    }
    
    bars_definition <- NULL
    
    if (
      identical(
        series_source,
        "category_values"
      ) &&
      nzchar(selected_bars)
    ) {
      
      matching_bars <- Filter(
        function(filter_definition) {
          identical(
            filter_definition$column,
            selected_bars
          )
        },
        row_filters
      )
      
      if (length(matching_bars) == 1) {
        bars_definition <-
          matching_bars[[1]]
      }
    }
    
    bar_value_choices <- if (
      !is.null(bars_definition)
    ) {
      bars_definition$choices
    } else {
      character()
    }
    
    existing_bar_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$bar_values)
    ) {
      existing_settings$bar_values
    } else {
      character()
    }
    
    existing_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$values)
    ) {
      existing_settings$values
    } else {
      character()
    }
    
    #
    # Ordinary filters exclude:
    #
    #   * the category variable
    #   * the bars variable in Category-values mode
    #
    ordinary_filters <- Filter(
      function(filter_definition) {
        
        filter_column <-
          filter_definition$column
        
        if (
          nzchar(selected_category) &&
          identical(
            filter_column,
            selected_category
          )
        ) {
          return(FALSE)
        }
        
        if (
          identical(
            series_source,
            "category_values"
          ) &&
          nzchar(selected_bars) &&
          identical(
            filter_column,
            selected_bars
          )
        ) {
          return(FALSE)
        }
        
        TRUE
      },
      row_filters
    )
    
    filter_inputs <- lapply(
      ordinary_filters,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "bar_chart_filter_",
            filter_definition$input_id
          ),
          label =
            filter_definition$label,
          choices =
            filter_definition$choices,
          selected =
            existing_filter_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      
      h4("Categories"),
      
      tags$p(
        class = "help-block",
        paste(
          "Choose the variable whose values will appear",
          "along the category axis."
        )
      ),
      
      selectInput(
        inputId = "bar_chart_categories",
        label = "Category variable",
        choices = c(
          "Select a variable" = "",
          category_choices
        ),
        selected =
          selected_category,
        width = "100%"
      ),
      
      if (nzchar(selected_category)) {
        
        selectizeInput(
          inputId =
            "bar_chart_category_values",
          label = paste0(
            selected_category,
            " values"
          ),
          choices =
            category_value_choices,
          selected =
            existing_category_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder =
              "All values"
          ),
          width = "100%"
        )
      },
      
      tags$hr(),
      
      h4("Series"),
      
      if (
        identical(
          series_source,
          "value_columns"
        )
      ) {
        
        tagList(
          
          tags$p(
            class = "help-block",
            paste(
              "Each selected value column will become",
              "a separate bar series."
            )
          ),
          
          selectizeInput(
            inputId =
              "bar_chart_value_columns",
            label =
              calculation_data$pivot_label,
            choices =
              calculation_data$pivot_columns,
            selected =
              existing_values,
            multiple = TRUE,
            options = list(
              plugins = list(
                "remove_button"
              ),
              placeholder =
                "Select one or more values"
            ),
            width = "100%"
          )
        )
        
      } else {
        
        tagList(
          
          tags$p(
            class = "help-block",
            paste(
              "Choose one numeric value column, then choose",
              "the category whose values should become the",
              "separate bar series."
            )
          ),
          
          selectInput(
            inputId =
              "bar_chart_value_column",
            label =
              calculation_data$pivot_label,
            choices = c(
              "Select a value" = "",
              calculation_data$pivot_columns
            ),
            selected = if (
              length(existing_values) > 0
            ) {
              existing_values[[1]]
            } else {
              ""
            },
            width = "100%"
          ),
          
          selectInput(
            inputId = "bar_chart_bars",
            label = "Series variable",
            choices = c(
              "Select a variable" = "",
              stats::setNames(
                available_bar_variables,
                available_bar_variables
              )
            ),
            selected =
              selected_bars,
            width = "100%"
          ),
          
          if (nzchar(selected_bars)) {
            
            selectizeInput(
              inputId =
                "bar_chart_bar_values",
              label = paste0(
                selected_bars,
                " values"
              ),
              choices =
                bar_value_choices,
              selected =
                existing_bar_values,
              multiple = TRUE,
              options = list(
                plugins = list(
                  "remove_button"
                ),
                placeholder =
                  "Select series"
              ),
              width = "100%"
            )
          }
        )
      },
      
      h4("Label format"),
      
      textInput(
        inputId = "bar_unit",
        label = "Unit",
        value = "",
        width = "100%"
      ),
      
      fluidRow(
        column(
          width = 6,
          
          numericInput(
            inputId = "bar_dp",
            label = "Number of decimal places",
            value = 0,
            min = 0,
            max = 10,
            step = 1,
            width = "100%"
          )
        ),
        
        column(
          width = 6,
          
          tags$div(
            style = "margin-top: 25px;",
            
            checkboxInput(
              inputId = "bar_comma_separator",
              label = "Use comma separator",
              value = TRUE
            )
          )
        )
      ),
      
      tags$hr(),
      
      h4("Additional filters"),
      
      tags$p(
        class = "help-block",
        paste(
          "Leave a filter blank to include all values.",
          "Year filters include dynamic Latest year,",
          "Previous year and Earliest year options."
        )
      ),
      
      if (length(filter_inputs) > 0) {
        tagList(
          filter_inputs
        )
      } else {
        tags$em(
          "No additional filters are available."
        )
      }
    )
  })
  
  
  ### Finish bar chart configuration ####
  
  observeEvent(
    input$finish_bar_chart_configuration,
    {
      
      chart_number <-
        active_bar_chart()
      
      modal_data <-
        bar_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      series_source <-
        modal_data$series_source
      
      categories <-
        input$bar_chart_categories
      
      if (
        is.null(categories) ||
        !nzchar(categories)
      ) {
        showNotification(
          "Choose a category variable.",
          type = "error"
        )
        
        return()
      }
      
      category_values <-
        input$bar_chart_category_values
      
      unit <- input$bar_unit
      dp <- input$bar_dp
      comma_separator <- input$bar_comma_separator
      
      if (is.null(category_values)) {
        category_values <-
          character()
      }
      
      #
      # Read the value / series configuration.
      #
      if (
        identical(
          series_source,
          "value_columns"
        )
      ) {
        
        values <-
          input$bar_chart_value_columns
        
        if (
          is.null(values) ||
          length(values) == 0
        ) {
          showNotification(
            paste(
              "Select at least one value",
              "column for the bar chart."
            ),
            type = "error"
          )
          
          return()
        }
        
        bars <- ""
        
        bar_values <-
          character()
        
      } else {
        
        value <-
          input$bar_chart_value_column
        
        if (
          is.null(value) ||
          !nzchar(value)
        ) {
          showNotification(
            "Choose a value column.",
            type = "error"
          )
          
          return()
        }
        
        values <- as.character(
          value
        )
        
        bars <- input$bar_chart_bars
        
        if (
          is.null(bars) ||
          !nzchar(bars)
        ) {
          showNotification(
            "Choose a series variable.",
            type = "error"
          )
          
          return()
        }
        
        bar_values <-
          input$bar_chart_bar_values
        
        if (
          is.null(bar_values) ||
          length(bar_values) == 0
        ) {
          showNotification(
            paste(
              "Select at least one value",
              "for the series variable."
            ),
            type = "error"
          )
          
          return()
        }
      }
      
      #
      # Capture remaining filters.
      #
      selected_filters <- list()
      
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        column_name <-
          filter_definition$column
        
        #
        # Category and series dimensions are stored
        # separately rather than duplicated here.
        #
        if (
          identical(
            column_name,
            categories
          )
        ) {
          next
        }
        
        if (
          identical(
            series_source,
            "category_values"
          ) &&
          identical(
            column_name,
            bars
          )
        ) {
          next
        }
        
        input_id <- paste0(
          "bar_chart_filter_",
          filter_definition$input_id
        )
        
        selected_values <-
          input[[
            input_id
          ]]
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          selected_filters[[
            column_name
          ]] <- as.character(
            selected_values
          )
        }
      }
      
      #
      # Preserve the presentation controls already
      # entered in the accordion.
      #
      label_format <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_bar_label_format"
        )
      ]]
      
      stacked <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_bar_stacked"
        )
      ]]
      
      align <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_bar_align"
        )
      ]]
      
      y_label <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_bar_y_label"
        )
      ]]
      
      if (is.null(label_format)) {
        label_format <- ""
      }
      
      if (is.null(stacked)) {
        stacked <- FALSE
      }
      
      if (is.null(align)) {
        align <- "vertical"
      }
      
      if (is.null(y_label)) {
        y_label <- ""
      }
      
      page_bar_chart_settings[[
        as.character(
          chart_number
        )
      ]] <- list(
        configured = TRUE,
        matrix =
          calculation_data$matrix,
        pivot_label =
          calculation_data$pivot_label,
        series_source =
          series_source,
        categories =
          categories,
        category_values =
          as.character(
            category_values
          ),
        values =
          as.character(
            values
          ),
        bars =
          bars,
        bar_values =
          as.character(
            bar_values
          ),
        unit = unit,
        dp = dp,
        comma_separator = comma_separator,
        filters =
          selected_filters,
        label_format =
          label_format,
        stacked =
          isTRUE(stacked),
        align =
          align,
        y_label =
          y_label
      )
      
      summary_text <- if (
        identical(
          series_source,
          "value_columns"
        )
      ) {
        paste0(
          length(values),
          if (length(values) == 1) {
            " value series configured"
          } else {
            " value series configured"
          }
        )
      } else {
        paste0(
          length(bar_values),
          if (length(bar_values) == 1) {
            " category series configured"
          } else {
            " category series configured"
          }
        )
      }
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_bar_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Render the line selection modal ####
  output$line_chart_filters_ui <- renderUI({
    chart_data <- line_chart_data()
    
    req(chart_data)
    
    calculation_data <- chart_data$calculation_data
    
    filter_inputs <- lapply(
      calculation_data$row_filters,
      function(filter_definition) {
        
        # Year range is handled separately in the accordion,
        # so do not duplicate the time filter here.
        if (isTRUE(filter_definition$is_year)) {
          return(NULL)
        }
        
        selectizeInput(
          inputId = paste0(
            "line_chart_",
            filter_definition$input_id
          ),
          label = filter_definition$label,
          choices = filter_definition$choices,
          selected = character(),
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      filter_inputs,
      
      selectizeInput(
        inputId = "line_chart_columns",
        label = calculation_data$pivot_label,
        choices = calculation_data$pivot_columns,
        selected = character(),
        multiple = TRUE,
        options = list(
          plugins = list(
            "remove_button"
          ),
          placeholder = "Select one or more lines"
        ),
        width = "100%"
      )
    )
  })
  
  #### Store the modal result when Done is clicked ####
  observeEvent(
    input$finish_line_chart_configuration,
    {
      
      chart_number <- active_line_chart()
      chart_data <- line_chart_data()
      
      req(chart_number)
      req(chart_data)
      
      lines <- line_chart_modal_lines()
      
      current <- active_line_number()
      
      lines[[current]] <-
        capture_current_line_chart_line()
      
      invalid_lines <- vapply(
        lines,
        function(line) {
          is.null(line$column) ||
            !nzchar(line$column)
        },
        logical(1)
      )
      
      if (any(invalid_lines)) {
        showNotification(
          paste0(
            "Choose a value for line ",
            which(invalid_lines)[1],
            "."
          ),
          type = "error"
        )
        
        return()
      }
      
      invalid_labels <- vapply(
        lines,
        function(line) {
          is.null(line$label) ||
            !nzchar(trimws(line$label))
        },
        logical(1)
      )
      
      if (any(invalid_labels)) {
        showNotification(
          paste0(
            "Enter a label for line ",
            which(invalid_labels)[1],
            "."
          ),
          type = "error"
        )
        
        return()
      }
      
      dp <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_dp"
        )
      ]]
      
      comma_separator <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_comma_separator"
        )
      ]]
      
      year_mode <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_year_mode"
        )
      ]]
      
      recent_years <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_recent_years"
        )
      ]]
      
      if (
        is.null(year_mode) ||
        !year_mode %in% c(
          "all",
          "recent"
        )
      ) {
        year_mode <- "all"
      }
      
      if (
        is.null(recent_years) ||
        is.na(recent_years)
      ) {
        recent_years <- 5L
      }
      
      page_line_chart_settings[[
        as.character(chart_number)
      ]] <- list(
        matrix = chart_data$calculation_data$matrix,
        year_column = chart_data$column,
        available_years = chart_data$values,
        pivot_label = chart_data$calculation_data$pivot_label,
        year_mode = year_mode,
        recent_years = as.integer(recent_years),
        lines = lines
      )
      
      summary_text <- paste0(
        length(lines),
        if (length(lines) == 1) {
          " line configured"
        } else {
          " lines configured"
        }
      )
      
      input_id <- paste0(
        "page_chart_",
        chart_number,
        "_lines_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    }
  )
  
  ### Temporary count button observer ####
  observeEvent(
    input$save_page_design_chart_count,
    {
      
      requested_count <- as.integer(
        input$page_design_chart_count
      )
      
      if (
        length(requested_count) != 1 ||
        is.na(requested_count) ||
        requested_count < 0 ||
        requested_count > 3
      ) {
        showNotification(
          "Choose between 0 and 3 charts.",
          type = "error"
        )
        
        return()
      }
      
      observeEvent(
        input$save_page_design_chart_count,
        {
          
          req(folder())
          req(selected_page_design())
          
          requested_count <- as.integer(
            input$page_design_chart_count
          )
          
          if (
            length(requested_count) != 1 ||
            is.na(requested_count) ||
            requested_count < 0 ||
            requested_count > 3
          ) {
            showNotification(
              "Choose between 0 and 3 charts.",
              type = "error"
            )
            
            return()
          }
          
          tryCatch(
            {
              update_page_chart_count(
                project_root = folder(),
                page_href = selected_page_design(),
                chart_count = requested_count
              )
              
              actual_count <- count_page_charts(
                project_root = folder(),
                page_href = selected_page_design()
              )
              
              page_chart_editor_count(
                actual_count
              )
              
              page_chart_values(
                read_page_chart_titles(
                  project_root = folder(),
                  page_href = selected_page_design()
                )
              )
              
              updateNumericInput(
                session = session,
                inputId = "page_design_chart_count",
                value = actual_count
              )
              
              page_design_version(
                page_design_version() + 1
              )
              
              showNotification(
                if (actual_count == 1) {
                  "Page updated to 1 chart."
                } else {
                  paste0(
                    "Page updated to ",
                    actual_count,
                    " charts."
                  )
                },
                type = "message"
              )
            },
            error = function(error) {
              
              showNotification(
                paste(
                  "The page charts could not be updated:",
                  conditionMessage(error)
                ),
                type = "error",
                duration = NULL
              )
            }
          )
        },
        ignoreInit = TRUE
      )
    }
  )
  
  ## Render chart-specific UI ####
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        output_id <- paste0(
          "page_chart_",
          current_chart,
          "_type_options"
        )
        
        output[[output_id]] <- renderUI({
          
          chart_type <- input[[
            paste0(
              "page_chart_",
              current_chart,
              "_type"
            )
          ]]
          
          matrix <- input[[
            paste0(
              "page_chart_",
              current_chart,
              "_matrix"
            )
          ]]
          
          if (
            is.null(chart_type) ||
            !nzchar(chart_type) ||
            is.null(matrix) ||
            !nzchar(matrix)
          ) {
            return(NULL)
          }
          
          #
          # LINE CHART
          #
          
          if (identical(chart_type, "line")) {
            
            existing_settings <- page_line_chart_settings[[
              as.character(current_chart)
            ]]
            
            year_mode <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$year_mode)
            ) {
              existing_settings$year_mode
            } else {
              "all"
            }
            
            recent_years <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$recent_years)
            ) {
              existing_settings$recent_years
            } else {
              5L
            }
            
            lines_summary <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$lines) &&
              length(existing_settings$lines) > 0
            ) {
              paste0(
                length(existing_settings$lines),
                if (
                  length(existing_settings$lines) == 1
                ) {
                  " line configured"
                } else {
                  " lines configured"
                }
              )
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Line chart options"),
                
                radioButtons(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_year_mode"
                  ),
                  label = "Year range",
                  choices = c(
                    "All years" = "all",
                    "Most recent years" = "recent"
                  ),
                  selected = year_mode,
                  inline = TRUE
                ),
                
                conditionalPanel(
                  condition = sprintf(
                    "input['page_chart_%d_year_mode'] == 'recent'",
                    current_chart
                  ),
                  
                  numericInput(
                    inputId = paste0(
                      "page_chart_",
                      current_chart,
                      "_recent_years"
                    ),
                    label = "Number of most recent years",
                    value = recent_years,
                    min = 1,
                    step = 1,
                    width = "220px"
                  )
                ),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Lines"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_lines_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = lines_summary,
                      readonly = "readonly",
                      placeholder = "No lines configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_lines_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                textInput(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_unit"
                  ),
                  label = "Unit",
                  value = if (
                    !is.null(existing_settings) &&
                    !is.null(existing_settings$unit)
                  ) {
                    existing_settings$unit
                  } else {
                    ""
                  },
                  width = "220px"
                ),
                
                tags$hr(),
                
                
                h4("Label format"),
                
                fluidRow(
                  column(
                    width = 6,
                    
                    numericInput(
                      inputId = paste0(
                        "page_chart_",
                        current_chart,
                        "_dp"
                      ),
                      label = "Number of decimal places",
                      value = if (
                        !is.null(existing_settings) &&
                        !is.null(existing_settings$dp)
                      ) {
                        existing_settings$dp
                      } else {
                        0
                      },
                      min = 0,
                      max = 10,
                      step = 1,
                      width = "100%"
                    )
                  ),
                  
                  column(
                    width = 6,
                    
                    tags$div(
                      style = "margin-top: 25px;",
                      
                      checkboxInput(
                        inputId = paste0(
                          "page_chart_",
                          current_chart,
                          "_comma_separator"
                        ),
                        label = "Use comma separator",
                        value = if (
                          !is.null(existing_settings) &&
                          !is.null(existing_settings$comma_separator)
                        ) {
                          isTRUE(existing_settings$comma_separator)
                        } else {
                          TRUE
                        }
                      )
                    )
                  )
                ),
                
                checkboxInput(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_show_points"
                  ),
                  label = "Show points",
                  value = if (
                    !is.null(existing_settings) &&
                    !is.null(existing_settings$show_points)
                  ) {
                    isTRUE(
                      existing_settings$show_points
                    )
                  } else {
                    TRUE
                  }
                )
              )
            )
          }
          
          #
          # BAR CHART
          #
          
          if (identical(chart_type, "bar")) {
            
            existing_settings <- page_bar_chart_settings[[
              as.character(current_chart)
            ]]
            
            series_source <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$series_source)
            ) {
              existing_settings$series_source
            } else {
              "value_columns"
            }
            
            label_format <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$label_format)
            ) {
              existing_settings$label_format
            } else {
              ""
            }
            
            stacked <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$stacked)
            ) {
              isTRUE(
                existing_settings$stacked
              )
            } else {
              FALSE
            }
            
            align <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$align)
            ) {
              existing_settings$align
            } else {
              "vertical"
            }
            
            y_label <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$y_label)
            ) {
              existing_settings$y_label
            } else {
              ""
            }
            
            data_summary <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$configured) &&
              isTRUE(existing_settings$configured)
            ) {
              "Bar data configured"
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Bar chart options"),
                
                radioButtons(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_series_source"
                  ),
                  label = "Series source",
                  choices =
                    page_bar_series_source_choices(),
                  selected = series_source
                ),
                
                tags$p(
                  class = "help-block",
                  
                  conditionalPanel(
                    condition = sprintf(
                      paste0(
                        "input['page_chart_%d_bar_series_source'] ",
                        "== 'value_columns'"
                      ),
                      current_chart
                    ),
                    
                    paste(
                      "Value columns creates one series for each",
                      "selected numeric column."
                    )
                  ),
                  
                  conditionalPanel(
                    condition = sprintf(
                      paste0(
                        "input['page_chart_%d_bar_series_source'] ",
                        "== 'category_values'"
                      ),
                      current_chart
                    ),
                    
                    paste(
                      "Category values uses one numeric value column",
                      "and creates separate series from the values",
                      "of another category."
                    )
                  )
                ),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Bar data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_bar_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No bar data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_bar_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                selectInput(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_label_format"
                  ),
                  label = "Label format",
                  choices =
                    page_bar_label_format_choices(),
                  selected = label_format,
                  width = "220px"
                ),
                
                checkboxInput(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_stacked"
                  ),
                  label = "Stack bars",
                  value = stacked
                ),
                
                radioButtons(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_align"
                  ),
                  label = "Bar direction",
                  choices =
                    page_bar_alignment_choices(),
                  selected = align,
                  inline = TRUE
                ),
                
                textInput(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_bar_y_label"
                  ),
                  label = "Axis label",
                  value = y_label,
                  width = "100%",
                  placeholder = paste(
                    "For example Population, Age or %"
                  )
                )
              )
            )
          }
          
          #
          # PIE CHART
          #
          
          if (identical(chart_type, "pie")) {
            
            existing_settings <- page_pie_chart_settings[[
              as.character(current_chart)
            ]]
            
            pie_type <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$type) &&
              existing_settings$type %in% c(
                "pie",
                "doughnut"
              )
            ) {
              existing_settings$type
            } else {
              "pie"
            }
            
            data_summary <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$values) &&
              length(existing_settings$values) > 0
            ) {
              paste0(
                length(existing_settings$values),
                if (
                  length(existing_settings$values) == 1
                ) {
                  " slice configured"
                } else {
                  " slices configured"
                }
              )
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Pie chart options"),
                
                radioButtons(
                  inputId = paste0(
                    "page_chart_",
                    current_chart,
                    "_pie_type"
                  ),
                  label = "Chart style",
                  choices = page_pie_type_choices(),
                  selected = pie_type,
                  inline = TRUE
                ),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Pie data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_pie_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No pie data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_pie_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                tags$p(
                  class = "help-block",
                  paste(
                    "Choose two or more values to create the chart slices.",
                    "Filters will determine the observation used for the chart."
                  )
                )
              )
            )
          }
          
          #
          # TREEMAP
          #
          
          if (identical(chart_type, "treemap")) {
            
            existing_settings <- page_treemap_chart_settings[[
              as.character(current_chart)
            ]]
            
            data_summary <- if (
              !is.null(existing_settings) &&
              isTRUE(existing_settings$configured)
            ) {
              
              category_count <- length(
                existing_settings$category_values
              )
              
              if (category_count > 0) {
                paste0(
                  category_count,
                  if (category_count == 1) {
                    " category configured"
                  } else {
                    " categories configured"
                  }
                )
              } else {
                "Treemap data configured"
              }
              
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Treemap options"),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Treemap data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_treemap_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No treemap data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_treemap_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                tags$p(
                  class = "help-block",
                  paste(
                    "Choose the category variable used for the rectangles,",
                    "the values to include, and the numeric value used",
                    "to size each rectangle."
                  )
                )
              )
            )
          }
          
          #
          # POPULATION PYRAMID
          #
          
          if (identical(chart_type, "pyramid")) {
            
            existing_settings <- page_pyramid_chart_settings[[
              as.character(current_chart)
            ]]
            
            data_summary <- if (
              !is.null(existing_settings) &&
              isTRUE(existing_settings$configured)
            ) {
              paste0(
                existing_settings$values[[1]],
                " / ",
                existing_settings$values[[2]]
              )
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Population pyramid options"),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Pyramid data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_pyramid_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No pyramid data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_pyramid_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                tags$p(
                  class = "help-block",
                  paste(
                    "Choose the year, category variable and two numeric",
                    "values used for the left and right sides of the pyramid."
                  )
                )
              )
            )
          }
          
          #
          # TABLE
          #
          
          if (identical(chart_type, "table")) {
            
            existing_settings <- page_table_settings[[
              as.character(current_chart)
            ]]
            
            data_summary <- if (
              !is.null(existing_settings) &&
              isTRUE(existing_settings$configured) &&
              !is.null(existing_settings$columns)
            ) {
              paste0(
                length(existing_settings$columns),
                if (length(existing_settings$columns) == 1) {
                  " column configured"
                } else {
                  " columns configured"
                }
              )
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Table options"),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Table data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_table_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No table data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_table_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                tags$p(
                  class = "help-block",
                  paste(
                    "Choose the rows used by the table and configure",
                    "the columns that should be displayed."
                  )
                )
              )
            )
          }
          
          #
          # MAP
          #
          
          if (identical(chart_type, "map")) {
            
            existing_settings <- page_map_chart_settings[[
              as.character(current_chart)
            ]]
            
            data_summary <- if (
              !is.null(existing_settings) &&
              isTRUE(existing_settings$configured)
            ) {
              
              paste0(
                existing_settings$area,
                " / ",
                existing_settings$value
              )
              
            } else {
              ""
            }
            
            return(
              tagList(
                
                tags$hr(),
                
                h4("Map options"),
                
                tags$div(
                  class = "form-group",
                  
                  tags$label("Map data"),
                  
                  tags$div(
                    class = "input-group",
                    
                    tags$input(
                      id = paste0(
                        "page_chart_",
                        current_chart,
                        "_map_data_summary"
                      ),
                      type = "text",
                      class = "form-control",
                      value = data_summary,
                      readonly = "readonly",
                      placeholder = "No map data configured"
                    ),
                    
                    tags$span(
                      class = "input-group-btn",
                      
                      actionButton(
                        inputId = paste0(
                          "configure_page_chart_map_",
                          current_chart
                        ),
                        label = "Configure",
                        icon = icon("sliders"),
                        class = "btn-default"
                      )
                    )
                  )
                ),
                
                tags$p(
                  class = "help-block",
                  paste(
                    "Choose the geographic area, the value used to shade",
                    "the map, and any additional filters."
                  )
                )
              )
            )
          }
          
          NULL
        })
        
        outputOptions(
          output,
          output_id,
          suspendWhenHidden = FALSE
        )
      })
    }
  )
  
  ### Render one line at a time ####
  output$line_chart_line_editor_ui <- renderUI({
    
    chart_data <- line_chart_data()
    req(chart_data)
    
    lines <- line_chart_modal_lines()
    
    line_number <- active_line_number()
    
    req(
      line_number >= 1,
      line_number <= length(lines)
    )
    
    current_line <- lines[[
      line_number
    ]]
    
    calculation_data <- chart_data$calculation_data
    
    filter_inputs <- lapply(
      calculation_data$row_filters,
      function(filter_definition) {
        
        # Time is controlled by Year range outside the modal.
        if (isTRUE(filter_definition$is_year)) {
          return(NULL)
        }
        
        current_values <- current_line$filters[[
          filter_definition$column
        ]]
        
        if (is.null(current_values)) {
          current_values <- character()
        }
        
        selectizeInput(
          inputId = paste0(
            "line_chart_filter_",
            filter_definition$input_id
          ),
          label = filter_definition$label,
          choices = filter_definition$choices,
          selected = current_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      tags$div(
        style = paste(
          "display: flex;",
          "justify-content: space-between;",
          "align-items: center;",
          "margin-bottom: 15px;"
        ),
        
        tags$strong(
          paste(
            "Line",
            line_number,
            "of",
            length(lines)
          )
        ),
        
        tags$div(
          if (line_number > 1) {
            actionButton(
              "previous_line_chart_line",
              "Previous",
              icon = icon("chevron-left"),
              class = "btn-default btn-sm"
            )
          },
          
          if (line_number < length(lines)) {
            actionButton(
              "next_line_chart_line",
              "Next",
              icon = icon("chevron-right"),
              class = "btn-default btn-sm"
            )
          }
        )
      ),
      
      textInput(
        inputId = "line_chart_line_label",
        label = "Line label",
        value = if (
          !is.null(current_line$label)
        ) {
          current_line$label
        } else {
          ""
        },
        width = "100%",
        placeholder = "Enter a label for this line"
      ),
      
      filter_inputs,
      
      selectInput(
        inputId = "line_chart_value_column",
        label = calculation_data$pivot_label,
        choices = c(
          "Select a value" = "",
          calculation_data$pivot_columns
        ),
        selected = if (
          !is.null(current_line$column)
        ) {
          current_line$column
        } else {
          ""
        },
        width = "100%"
      ),
      
      tags$hr(),
      
      actionButton(
        inputId = "add_another_line_chart_line",
        label = "Add another line",
        icon = icon("plus"),
        class = "btn-default"
      ),
      
      if (length(lines) > 1) {
        actionButton(
          inputId = "remove_line_chart_line",
          label = "Remove this line",
          icon = icon("trash"),
          class = "btn-danger"
        )
      }
    )
  })
  
  #### Capture the current line ####
  capture_current_line_chart_line <- function() {
    
    chart_data <- line_chart_data()
    req(chart_data)
    
    calculation_data <- chart_data$calculation_data
    
    selected_filters <- list()
    
    for (
      filter_definition in
      calculation_data$row_filters
    ) {
      
      if (isTRUE(filter_definition$is_year)) {
        next
      }
      
      input_id <- paste0(
        "line_chart_filter_",
        filter_definition$input_id
      )
      
      selected_values <- input[[
        input_id
      ]]
      
      if (
        !is.null(selected_values) &&
        length(selected_values) > 0
      ) {
        selected_filters[[
          filter_definition$column
        ]] <- as.character(
          selected_values
        )
      }
    }
    
    column <- input$line_chart_value_column
    
    if (is.null(column)) {
      column <- ""
    }
    
    label <- input$line_chart_line_label
    
    if (is.null(label)) {
      label <- ""
    }
    
    list(
      label = trimws(label),
      filters = selected_filters,
      column = column
    )
  }
  
  #### Wire previous and next ####
  observeEvent(
    input$previous_line_chart_line,
    {
      current <- active_line_number()
      
      if (current <= 1) {
        return()
      }
      
      lines <- line_chart_modal_lines()
      
      lines[[current]] <-
        capture_current_line_chart_line()
      
      line_chart_modal_lines(lines)
      active_line_number(current - 1L)
    },
    ignoreInit = TRUE
  )
  
  
  observeEvent(
    input$next_line_chart_line,
    {
      current <- active_line_number()
      lines <- line_chart_modal_lines()
      
      if (current >= length(lines)) {
        return()
      }
      
      lines[[current]] <-
        capture_current_line_chart_line()
      
      line_chart_modal_lines(lines)
      active_line_number(current + 1L)
    },
    ignoreInit = TRUE
  )
  
  #### Add another line ####
  observeEvent(
    input$add_another_line_chart_line,
    {
      current <- active_line_number()
      
      lines <- line_chart_modal_lines()
      
      lines[[current]] <-
        capture_current_line_chart_line()
      
      lines[[length(lines) + 1L]] <- list(
        label = "",
        filters = list(),
        column = ""
      )
      
      line_chart_modal_lines(lines)
      
      active_line_number(
        length(lines)
      )
    },
    ignoreInit = TRUE
  )
  
  #### Remove line ####
  observeEvent(
    input$remove_line_chart_line,
    {
      lines <- line_chart_modal_lines()
      
      if (length(lines) <= 1) {
        return()
      }
      
      current <- active_line_number()
      
      lines <- lines[-current]
      
      line_chart_modal_lines(lines)
      
      active_line_number(
        min(
          current,
          length(lines)
        )
      )
    },
    ignoreInit = TRUE
  )
  
  ### Connect the configure pie chart buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_pie_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "pie"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The pie chart data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_pie_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            active_pie_chart(
              current_chart
            )
            
            pie_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure pie data for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the values that should become pie slices",
                    "and use the filters to identify one observation."
                  )
                ),
                
                uiOutput(
                  "pie_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_pie_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render pie chart configuration modal ####
  
  output$pie_chart_configuration_ui <- renderUI({
    
    modal_data <- pie_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    pie_chart_calculation_data(
      calculation_data
    )
    
    existing_settings <-
      modal_data$existing_settings
    
    existing_unit <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$unit)
    ) {
      existing_settings$unit
    } else {
      ""
    }
    
    existing_dp <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$dp)
    ) {
      existing_settings$dp
    } else {
      0
    }
    
    existing_comma_separator <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$comma_separator)
    ) {
      isTRUE(
        existing_settings$comma_separator
      )
    } else {
      TRUE
    }
    
    existing_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$values)
    ) {
      existing_settings$values
    } else {
      character()
    }
    
    existing_slice_variable <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$slice_variable) &&
      length(existing_settings$slice_variable) > 0 &&
      !is.na(existing_settings$slice_variable[[1]]) &&
      nzchar(
        as.character(
          existing_settings$slice_variable[[1]]
        )
      )
    ) {
      as.character(
        existing_settings$slice_variable[[1]]
      )
    } else {
      calculation_data$pivot_label
    }
    
    tagList(
      
      h4("Slices"),
      
      tags$p(
        class = "help-block",
        paste(
          "Choose the variable used to define the pie slices,",
          "then select two or more values."
        )
      ),
      
      selectInput(
        inputId = "pie_chart_slice_variable",
        label = "Slice variable",
        choices = c(
          "Select a variable" = "",
          pie_slice_variable_choices(
            calculation_data
          )
        ),
        selected = existing_slice_variable,
        width = "100%"
      ),
      
      uiOutput(
        "pie_chart_slice_values_ui"
      ),
      
      tags$hr(),
      
      h4("Filters"),
      
      tags$p(
        class = "help-block",
        paste(
          "Use the filters to identify one row of data.",
          "Leave a filter blank only when the dataset still",
          "contains a single matching observation."
        )
      ),
      
      uiOutput(
        "pie_chart_filters_ui"
      ),
      
      h4("Label format"),
      
      textInput(
        inputId = "pie_unit",
        label = "Unit",
        value = existing_unit,
        width = "100%"
      ),
      
      fluidRow(
        column(
          width = 6,
          
          numericInput(
            inputId = "pie_dp",
            label = "Number of decimal places",
            value = existing_dp,
            min = 0,
            max = 10,
            step = 1,
            width = "100%"
          )
        ),
        
        column(
          width = 6,
          
          tags$div(
            style = "margin-top: 25px;",
            
            checkboxInput(
              inputId = "pie_comma_separator",
              label = "Use comma separator",
              value = TRUE
            )
          )
        )
      ),
    )
  })
  
  ### Pie chart filters UI ####
  output$pie_chart_filters_ui <- renderUI({
    
    calculation_data <- pie_chart_calculation_data()
    
    req(calculation_data)
    
    slice_variable <- input$pie_chart_slice_variable
    
    if (
      is.null(slice_variable) ||
      !nzchar(slice_variable)
    ) {
      return(NULL)
    }
    
    modal_data <- pie_chart_data()
    
    req(modal_data)
    
    existing_settings <- modal_data$existing_settings
    
    pie_filter_definitions <- Filter(
      function(filter_definition) {
        
        !identical(
          filter_definition$column,
          slice_variable
        )
      },
      calculation_data$row_filters
    )
    
    filter_inputs <- lapply(
      pie_filter_definitions,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "pie_chart_filter_",
            filter_definition$input_id
          ),
          label = filter_definition$label,
          choices = filter_definition$choices,
          selected = existing_filter_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      filter_inputs
    )
  })
  
  ### Pie chart slices UI ####
  output$pie_chart_slice_values_ui <- renderUI({
    
    calculation_data <- pie_chart_calculation_data()
    
    req(calculation_data)
    
    modal_data <- pie_chart_data()
    
    req(modal_data)
    
    existing_settings <- modal_data$existing_settings
    
    slice_variable <- input$pie_chart_slice_variable
    
    if (
      is.null(slice_variable) ||
      !nzchar(slice_variable)
    ) {
      return(NULL)
    }
    
    existing_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$values)
    ) {
      as.character(
        existing_settings$values
      )
    } else {
      character()
    }
    
    existing_value_column <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$value_column) &&
      length(existing_settings$value_column) > 0 &&
      !is.na(existing_settings$value_column[[1]]) &&
      nzchar(
        as.character(
          existing_settings$value_column[[1]]
        )
      )
    ) {
      as.character(
        existing_settings$value_column[[1]]
      )
    } else {
      ""
    }
    
    #
    # MODE 1:
    # Slice variable is the pivoted variable.
    #
    # Example:
    #   Slice variable = Farm size
    #
    if (identical(
      slice_variable,
      calculation_data$pivot_label
    )) {
      
      #
      # Only restore saved values when the saved
      # configuration was also using the pivoted
      # variable as its slice source.
      #
      selected_values <- if (
        !is.null(existing_settings) &&
        (
          is.null(existing_settings$slice_source) ||
          identical(
            existing_settings$slice_source,
            "pivot"
          )
        )
      ) {
        intersect(
          existing_values,
          calculation_data$pivot_columns
        )
      } else {
        character()
      }
      
      return(
        selectizeInput(
          inputId = "pie_chart_values",
          label = calculation_data$pivot_label,
          choices = calculation_data$pivot_columns,
          selected = selected_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "Select pie slices"
          ),
          width = "100%"
        )
      )
    }
    
    #
    # MODE 2:
    # Slice variable is a row variable.
    #
    # Example:
    #   Slice variable = Equality group
    #
    slice_metadata <- Filter(
      function(variable) {
        identical(
          as.character(
            variable$name
          )[1],
          slice_variable
        )
      },
      calculation_data$variables
    )
    
    if (length(slice_metadata) != 1) {
      return(
        tags$div(
          class = "alert alert-danger",
          "The selected slice variable could not be identified."
        )
      )
    }
    
    slice_values <- unname(
      unlist(
        slice_metadata[[1]]$values,
        use.names = FALSE
      )
    )
    
    slice_values <- as.character(
      slice_values
    )
    
    slice_values <- slice_values[
      !is.na(slice_values) &
        nzchar(trimws(slice_values))
    ]
    
    #
    # Restore saved row-slice selections only when
    # the saved slice variable matches the currently
    # selected one.
    #
    selected_values <- if (
      !is.null(existing_settings) &&
      identical(
        existing_settings$slice_source,
        "row"
      ) &&
      !is.null(existing_settings$slice_variable) &&
      identical(
        as.character(
          existing_settings$slice_variable
        )[1],
        slice_variable
      )
    ) {
      intersect(
        existing_values,
        slice_values
      )
    } else {
      character()
    }
    
    selected_value_column <- if (
      !is.null(existing_settings) &&
      identical(
        existing_settings$slice_source,
        "row"
      ) &&
      !is.null(existing_settings$slice_variable) &&
      identical(
        as.character(
          existing_settings$slice_variable
        )[1],
        slice_variable
      ) &&
      existing_value_column %in%
      calculation_data$pivot_columns
    ) {
      existing_value_column
    } else {
      ""
    }
    
    tagList(
      
      selectizeInput(
        inputId = "pie_chart_values",
        label = paste0(
          slice_variable,
          " values"
        ),
        choices = stats::setNames(
          slice_values,
          slice_values
        ),
        selected = selected_values,
        multiple = TRUE,
        options = list(
          plugins = list(
            "remove_button"
          ),
          placeholder = "Select pie slices"
        ),
        width = "100%"
      ),
      
      selectInput(
        inputId = "pie_chart_value_column",
        label = calculation_data$pivot_label,
        choices = c(
          "Select a value" = "",
          stats::setNames(
            calculation_data$pivot_columns,
            calculation_data$pivot_columns
          )
        ),
        selected = selected_value_column,
        width = "100%"
      )
    )
  })
  
  ### Finish pie chart configuration ####
  
  observeEvent(
    input$finish_pie_chart_configuration,
    {
      
      chart_number <-
        active_pie_chart()
      
      modal_data <-
        pie_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      slice_variable <-
        input$pie_chart_slice_variable
      
      if (
        is.null(slice_variable) ||
        !nzchar(slice_variable)
      ) {
        showNotification(
          "Choose the variable used for pie slices.",
          type = "error"
        )
        
        return()
      }
      
      selected_values <-
        input$pie_chart_values
      
      if (
        is.null(selected_values) ||
        length(selected_values) < 2
      ) {
        showNotification(
          "Choose at least two pie slices.",
          type = "error"
        )
        
        return()
      }
      
      selected_values <-
        as.character(
          selected_values
        )
      
      #
      # Determine whether slices come from:
      #
      #   1. pivoted CSV columns, e.g. Farm size
      #   2. values in a row variable, e.g. Equality group
      #
      slice_source <- if (
        identical(
          slice_variable,
          calculation_data$pivot_label
        )
      ) {
        "pivot"
      } else {
        "row"
      }
      
      #
      # Row-slice mode requires one pivoted value column
      # to provide the numeric value for every slice.
      #
      value_column <- NULL
      
      if (identical(
        slice_source,
        "row"
      )) {
        
        value_column <-
          input$pie_chart_value_column
        
        if (
          is.null(value_column) ||
          !nzchar(value_column)
        ) {
          showNotification(
            paste0(
              "Choose a ",
              calculation_data$pivot_label,
              " value."
            ),
            type = "error"
          )
          
          return()
        }
        
        value_column <-
          as.character(
            value_column
          )[1]
      }
      
      selected_filters <- list()
      
      filtered_data <-
        calculation_data$data
      
      #
      # Apply the ordinary row filters.
      #
      # The selected slice variable is deliberately
      # excluded in row-slice mode because its selected
      # values are handled separately below.
      #
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        if (
          identical(
            slice_source,
            "row"
          ) &&
          identical(
            filter_definition$column,
            slice_variable
          )
        ) {
          next
        }
        
        input_id <- paste0(
          "pie_chart_filter_",
          filter_definition$input_id
        )
        
        selected_filter_values <-
          input[[
            input_id
          ]]
        
        if (
          is.null(selected_filter_values) ||
          length(selected_filter_values) == 0
        ) {
          next
        }
        
        selected_filter_values <-
          as.character(
            selected_filter_values
          )
        
        selected_filters[[
          filter_definition$column
        ]] <- selected_filter_values
        
        #
        # Convert dynamic year tokens to concrete values
        # for server-side validation only.
        #
        validation_values <-
          selected_filter_values
        
        if (isTRUE(
          filter_definition$is_year
        )) {
          
          year_values <- unique(
            as.character(
              calculation_data$data[[
                filter_definition$column
              ]]
            )
          )
          
          year_values <- year_values[
            !is.na(year_values) &
              nzchar(year_values)
          ]
          
          numeric_years <- suppressWarnings(
            as.numeric(
              year_values
            )
          )
          
          if (
            length(year_values) > 0 &&
            all(!is.na(numeric_years))
          ) {
            year_values <- year_values[
              order(
                numeric_years
              )
            ]
          } else {
            year_values <- sort(
              year_values
            )
          }
          
          if (
            "__LATEST_YEAR__" %in%
            validation_values
          ) {
            validation_values[
              validation_values ==
                "__LATEST_YEAR__"
            ] <- tail(
              year_values,
              1
            )
          }
          
          if (
            "__EARLIEST_YEAR__" %in%
            validation_values
          ) {
            validation_values[
              validation_values ==
                "__EARLIEST_YEAR__"
            ] <- head(
              year_values,
              1
            )
          }
          
          if (
            "__PREVIOUS_YEAR__" %in%
            validation_values
          ) {
            
            previous_value <- if (
              length(year_values) >= 2
            ) {
              year_values[
                length(year_values) - 1
              ]
            } else {
              year_values[[1]]
            }
            
            validation_values[
              validation_values ==
                "__PREVIOUS_YEAR__"
            ] <- previous_value
          }
        }
        
        filtered_data <- filtered_data[
          as.character(
            filtered_data[[
              filter_definition$column
            ]]
          ) %in%
            validation_values,
          ,
          drop = FALSE
        ]
      }
      
      #
      # MODE 1:
      # Existing behaviour.
      #
      # Pivoted columns are the slices, therefore the
      # remaining filters must identify exactly one row.
      #
      if (identical(
        slice_source,
        "pivot"
      )) {
        
        if (nrow(filtered_data) != 1) {
          
          showNotification(
            paste0(
              "The current filters return ",
              nrow(filtered_data),
              " rows. A pie chart using ",
              calculation_data$pivot_label,
              " slices must be based on exactly one row."
            ),
            type = "error",
            duration = NULL
          )
          
          return()
        }
      }
      
      #
      # MODE 2:
      # Row-variable values are the slices.
      #
      # Keep only the selected slice rows.
      #
      if (identical(
        slice_source,
        "row"
      )) {
        
        filtered_data <- filtered_data[
          as.character(
            filtered_data[[
              slice_variable
            ]]
          ) %in%
            selected_values,
          ,
          drop = FALSE
        ]
        
        #
        # Each selected slice value must identify exactly
        # one row after all other filters are applied.
        #
        slice_counts <- table(
          factor(
            as.character(
              filtered_data[[
                slice_variable
              ]]
            ),
            levels = selected_values
          )
        )
        
        if (
          nrow(filtered_data) !=
          length(selected_values) ||
          any(slice_counts != 1)
        ) {
          
          showNotification(
            paste0(
              "The current selections do not identify exactly one row ",
              "for each selected ",
              slice_variable,
              " value."
            ),
            type = "error",
            duration = NULL
          )
          
          return()
        }
        
        #
        # Confirm the selected numeric value column exists.
        #
        if (
          !value_column %in%
          names(filtered_data)
        ) {
          
          showNotification(
            paste0(
              "The selected ",
              calculation_data$pivot_label,
              " value was not found in the data."
            ),
            type = "error"
          )
          
          return()
        }
      }
      
      pie_type <- input[[
        paste0(
          "page_chart_",
          chart_number,
          "_pie_type"
        )
      ]]
      
      pie_unit <- input$pie_unit
      
      pie_dp <- input$pie_dp
      
      pie_comma_separator <- input$pie_comma_separator
      
      if (
        is.null(pie_type) ||
        !pie_type %in% c(
          "pie",
          "doughnut"
        )
      ) {
        pie_type <- "pie"
      }
      
      page_pie_chart_settings[[
        as.character(
          chart_number
        )
      ]] <- list(
        configured = TRUE,
        
        matrix =
          calculation_data$matrix,
        
        pivot_label =
          calculation_data$pivot_label,
        
        slice_source =
          slice_source,
        
        slice_variable =
          slice_variable,
        
        values =
          selected_values,
        
        value_column =
          value_column,
        
        filters =
          selected_filters,
        
        type =
          pie_type,
        
        unit = 
          pie_unit,
        
        dp =
          pie_dp,
        
        comma_separator =
          pie_comma_separator
      )
      
      summary_text <- paste0(
        length(selected_values),
        if (
          length(selected_values) == 1
        ) {
          " slice configured"
        } else {
          " slices configured"
        }
      )
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_pie_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Connect the configure treemap buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_treemap_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "treemap"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The treemap data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_treemap_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            active_treemap_chart(
              current_chart
            )
            
            treemap_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure treemap data for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the category variable and values",
                    "that should appear in the treemap."
                  )
                ),
                
                uiOutput(
                  "treemap_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_treemap_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Connect the configure treemap buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_treemap_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "treemap"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The treemap data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_treemap_chart_settings[[
                as.character(
                  current_chart
                )
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            active_treemap_chart(
              current_chart
            )
            
            treemap_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure treemap data for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the category variable and values",
                    "that should appear in the treemap."
                  )
                ),
                
                uiOutput(
                  "treemap_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_treemap_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render treemap configuration modal ####
  
  output$treemap_chart_configuration_ui <- renderUI({
    
    modal_data <- treemap_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    existing_settings <-
      modal_data$existing_settings
    
    existing_unit <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$unit)
    ) {
      existing_settings$unit
    } else {
      ""
    }
    
    existing_dp <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$dp)
    ) {
      existing_settings$dp
    } else {
      0
    }
    
    existing_comma_separator <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$comma_separator)
    ) {
      isTRUE(
        existing_settings$comma_separator
      )
    } else {
      TRUE
    }
    
    row_filters <-
      calculation_data$row_filters
    
    row_variable_names <- vapply(
      row_filters,
      function(filter_definition) {
        filter_definition$column
      },
      character(1)
    )
    
    #
    # Treemap categories may come either from a
    # row variable or from the pivoted variable.
    #
    category_variable_names <- unique(
      c(
        row_variable_names,
        calculation_data$pivot_label
      )
    )
    
    existing_category <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$categories) &&
      existing_settings$categories %in%
      category_variable_names
    ) {
      existing_settings$categories
    } else {
      ""
    }
    
    selected_category <-
      input$treemap_chart_categories
    
    if (
      is.null(selected_category) ||
      !selected_category %in%
      category_variable_names
    ) {
      selected_category <-
        existing_category
    }
    
    category_source <- if (
      nzchar(selected_category) &&
      identical(
        selected_category,
        calculation_data$pivot_label
      )
    ) {
      "pivot"
    } else {
      "row"
    }
    
    #
    # Work out the available category values.
    #
    if (
      identical(
        category_source,
        "pivot"
      )
    ) {
      
      category_value_choices <-
        stats::setNames(
          calculation_data$pivot_columns,
          calculation_data$pivot_columns
        )
      
    } else {
      
      category_definition <- NULL
      
      if (nzchar(selected_category)) {
        
        matching_category <- Filter(
          function(filter_definition) {
            identical(
              filter_definition$column,
              selected_category
            )
          },
          row_filters
        )
        
        if (length(matching_category) == 1) {
          category_definition <-
            matching_category[[1]]
        }
      }
      
      category_value_choices <- if (
        !is.null(category_definition)
      ) {
        category_definition$choices
      } else {
        character()
      }
    }
    
    existing_category_values <- if (
      !is.null(existing_settings) &&
      !is.null(
        existing_settings$category_values
      ) &&
      identical(
        existing_settings$categories,
        selected_category
      )
    ) {
      existing_settings$category_values
    } else {
      character()
    }
    
    existing_value <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$value)
    ) {
      existing_settings$value
    } else {
      ""
    }
    
    #
    # Row-category mode:
    # remove the selected category variable from
    # the ordinary filters.
    #
    # Pivot-category mode:
    # retain every row filter because those filters
    # identify the single source row.
    #
    ordinary_filters <- Filter(
      function(filter_definition) {
        
        if (
          identical(
            category_source,
            "row"
          ) &&
          nzchar(selected_category) &&
          identical(
            filter_definition$column,
            selected_category
          )
        ) {
          return(FALSE)
        }
        
        TRUE
      },
      row_filters
    )
    
    filter_inputs <- lapply(
      ordinary_filters,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "map_chart_filter_",
            filter_definition$input_id
          ),
          label =
            filter_definition$label,
          choices =
            filter_definition$choices,
          selected =
            existing_filter_values,
          multiple = !identical(
            selected_area,
            calculation_data$pivot_label
          ),
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = if (
              identical(
                selected_area,
                calculation_data$pivot_label
              )
            ) {
              "Select one value"
            } else {
              "No filter"
            }
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      
      h4("Categories"),
      
      selectInput(
        inputId =
          "treemap_chart_categories",
        label =
          "Category variable",
        choices = c(
          "Select a variable" = "",
          stats::setNames(
            category_variable_names,
            category_variable_names
          )
        ),
        selected =
          selected_category,
        width = "100%"
      ),
      
      if (nzchar(selected_category)) {
        
        selectizeInput(
          inputId =
            "treemap_chart_category_values",
          label = paste0(
            selected_category,
            " values"
          ),
          choices =
            category_value_choices,
          selected =
            existing_category_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "All values"
          ),
          width = "100%"
        )
      },
      
      #
      # Only row-category mode needs a separate
      # pivoted value column.
      #
      if (
        nzchar(selected_category) &&
        identical(
          category_source,
          "row"
        )
      ) {
        
        tagList(
          
          tags$hr(),
          
          h4("Value"),
          
          tags$p(
            class = "help-block",
            paste(
              "Choose the numeric value used to determine",
              "the size of each treemap rectangle."
            )
          ),
          
          selectInput(
            inputId =
              "treemap_chart_value",
            label =
              calculation_data$pivot_label,
            choices = c(
              "Select a value" = "",
              calculation_data$pivot_columns
            ),
            selected =
              existing_value,
            width = "100%"
          )
        )
      },
      
      tags$hr(),
      
      h4("Label format"),
      
      textInput(
        inputId = "tree_unit",
        label = "Unit",
        value = existing_unit,
        width = "100%"
      ),
      
      fluidRow(
        column(
          width = 6,
          
          numericInput(
            inputId = "tree_dp",
            label = "Number of decimal places",
            value = existing_dp,
            min = 0,
            max = 10,
            step = 1,
            width = "100%"
          )
        ),
        
        column(
          width = 6,
          
          tags$div(
            style = "margin-top: 25px;",
            
            checkboxInput(
              inputId = "tree_comma_separator",
              label = "Use comma separator",
              value = existing_comma_separator
            )
          )
        )
      ),
      
      tags$hr(),
      
      h4("Additional filters"),
      
      tags$p(
        class = "help-block",
        if (
          identical(
            category_source,
            "pivot"
          )
        ) {
          paste(
            "Use the filters to identify the row",
            "from which the category values should be read."
          )
        } else {
          paste(
            "Leave a filter blank to include all values.",
            "Dynamic year options can be used where available."
          )
        }
      ),
      
      if (length(filter_inputs) > 0) {
        tagList(
          filter_inputs
        )
      } else {
        tags$em(
          "No additional filters are available."
        )
      }
    )
  })
  
  ### Finish treemap configuration ####
  
  observeEvent(
    input$finish_treemap_chart_configuration,
    {
      
      chart_number <-
        active_treemap_chart()
      
      modal_data <-
        treemap_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      categories <-
        input$treemap_chart_categories
      
      if (
        is.null(categories) ||
        !nzchar(categories)
      ) {
        showNotification(
          "Choose a category variable.",
          type = "error"
        )
        
        return()
      }
      
      category_source <- if (
        identical(
          categories,
          calculation_data$pivot_label
        )
      ) {
        "pivot"
      } else {
        "row"
      }
      
      category_values <-
        input$treemap_chart_category_values
      
      if (is.null(category_values)) {
        category_values <-
          character()
      }
      
      category_values <-
        as.character(
          category_values
        )
      
      #
      # Row-category mode requires one pivoted
      # numeric value column.
      #
      value <- NULL
      
      if (
        identical(
          category_source,
          "row"
        )
      ) {
        
        value <-
          input$treemap_chart_value
        
        if (
          is.null(value) ||
          !nzchar(value)
        ) {
          showNotification(
            "Choose a value column.",
            type = "error"
          )
          
          return()
        }
        
        value <- as.character(
          value
        )[1]
      }
      
      selected_filters <- list()
      
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        column_name <-
          filter_definition$column
        
        #
        # In row-category mode the category variable
        # is controlled by category_values, not by an
        # additional filter.
        #
        if (
          identical(
            category_source,
            "row"
          ) &&
          identical(
            column_name,
            categories
          )
        ) {
          next
        }
        
        input_id <- paste0(
          "treemap_chart_filter_",
          filter_definition$input_id
        )
        
        selected_values <-
          input[[
            input_id
          ]]
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          selected_filters[[
            column_name
          ]] <- as.character(
            selected_values
          )
        }
      }
      
      #
      # Pivot-category mode must resolve to exactly
      # one source row.
      #
      if (
        identical(
          category_source,
          "pivot"
        )
      ) {
        
        filtered_data <-
          calculation_data$data
        
        for (
          filter_definition in
          calculation_data$row_filters
        ) {
          
          selected_values <-
            selected_filters[[
              filter_definition$column
            ]]
          
          if (
            is.null(selected_values) ||
            length(selected_values) == 0
          ) {
            next
          }
          
          validation_values <-
            selected_values
          
          if (
            isTRUE(
              filter_definition$is_year
            )
          ) {
            
            validation_values <-
              resolve_year_filter_values(
                column_values =
                  filtered_data[[
                    filter_definition$column
                  ]],
                selected_values =
                  selected_values
              )
          }
          
          filtered_data <- filtered_data[
            as.character(
              filtered_data[[
                filter_definition$column
              ]]
            ) %in%
              validation_values,
            ,
            drop = FALSE
          ]
        }
        
        if (nrow(filtered_data) != 1) {
          
          showNotification(
            paste0(
              "The current filters return ",
              nrow(filtered_data),
              " rows. A treemap using ",
              calculation_data$pivot_label,
              " as its category must be based on exactly one row."
            ),
            type = "error",
            duration = NULL
          )
          
          return()
        }
      }
      
      tree_unit <- input$tree_unit
      
      tree_dp <- input$tree_dp
      
      tree_comma_separator <- input$tree_comma_separator
      
      page_treemap_chart_settings[[
        as.character(
          chart_number
        )
      ]] <- list(
        configured = TRUE,
        
        matrix =
          calculation_data$matrix,
        
        pivot_label =
          calculation_data$pivot_label,
        
        category_source =
          category_source,
        
        categories =
          categories,
        
        category_values =
          category_values,
        
        value =
          value,
        
        filters =
          selected_filters,
        
        unit = 
          tree_unit,
        
        dp =
          tree_dp,
        
        comma_separator =
          tree_comma_separator
        
      )
      
      summary_text <- if (
        length(category_values) > 0
      ) {
        paste0(
          length(category_values),
          if (
            length(category_values) == 1
          ) {
            " category configured"
          } else {
            " categories configured"
          }
        )
      } else {
        "Treemap data configured"
      }
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_treemap_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Connect the configure pyramid buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_pyramid_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "pyramid"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The population pyramid data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_pyramid_chart_settings[[
                as.character(current_chart)
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            active_pyramid_chart(
              current_chart
            )
            
            pyramid_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure population pyramid for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the year, category variable and the",
                    "two values that should appear on either side",
                    "of the pyramid."
                  )
                ),
                
                uiOutput(
                  "pyramid_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_pyramid_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render pyramid configuration modal ####
  
  output$pyramid_chart_configuration_ui <- renderUI({
    
    modal_data <- pyramid_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    existing_settings <-
      modal_data$existing_settings
    
    row_filters <-
      calculation_data$row_filters
    
    row_variable_names <- vapply(
      row_filters,
      function(filter_definition) {
        filter_definition$column
      },
      character(1)
    )
    
    #
    # Identify the year column.
    #
    # Prefer a row-filter definition marked as a year variable,
    # but fall back to any data column whose name contains "year".
    #
    year_definitions <- Filter(
      function(filter_definition) {
        isTRUE(filter_definition$is_year)
      },
      row_filters
    )
    
    if (length(year_definitions) > 0) {
      
      year_column <-
        year_definitions[[1]]$column
      
    } else {
      
      data_columns <- names(
        calculation_data$data
      )
      
      year_candidates <- data_columns[
        grepl(
          "year",
          data_columns,
          ignore.case = TRUE
        )
      ]
      
      year_column <- if (
        length(year_candidates) > 0
      ) {
        year_candidates[[1]]
      } else {
        ""
      }
    }
    
    #
    # Read the actual year values directly from the data.
    #
    year_values <- if (
      nzchar(year_column) &&
      year_column %in% names(calculation_data$data)
    ) {
      
      unique(
        as.character(
          calculation_data$data[[
            year_column
          ]]
        )
      )
      
    } else {
      character()
    }
    
    year_values <- year_values[
      !is.na(year_values) &
        nzchar(year_values)
    ]
    
    #
    # Sort numeric years correctly.
    #
    numeric_years <- suppressWarnings(
      as.numeric(year_values)
    )
    
    if (
      length(year_values) > 0 &&
      all(!is.na(numeric_years))
    ) {
      year_values <- year_values[
        order(numeric_years)
      ]
    }
    
    #
    # Build dropdown choices.
    #
    # Even for a single-year dataset, offer:
    #
    #   Latest year
    #   2021
    #
    if (length(year_values) == 1) {
      
      year_choices <- c(
        "Latest year" = "__LATEST_YEAR__",
        stats::setNames(
          year_values,
          year_values
        )
      )
      
    } else if (length(year_values) > 1) {
      
      year_choices <- c(
        "Latest year" = "__LATEST_YEAR__",
        "Previous year" = "__LAST_YEAR__",
        "Earliest year" = "__FIRST_YEAR__",
        stats::setNames(
          year_values,
          year_values
        )
      )
      
    } else {
      
      year_choices <- c(
        "Latest year" = "__LATEST_YEAR__"
      )
    }
    
    existing_year <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$year) &&
      existing_settings$year %in%
      unname(year_choices)
    ) {
      existing_settings$year
    } else {
      "__LATEST_YEAR__"
    }
    
    #
    # Category variable.
    #
    category_variables <- setdiff(
      row_variable_names,
      year_column
    )
    
    existing_category <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$categories) &&
      existing_settings$categories %in%
      category_variables
    ) {
      existing_settings$categories
    } else {
      ""
    }
    
    selected_category <-
      input$pyramid_chart_categories
    
    if (
      is.null(selected_category) ||
      !selected_category %in%
      category_variables
    ) {
      selected_category <-
        existing_category
    }
    
    category_definition <- NULL
    
    if (nzchar(selected_category)) {
      
      matching_category <- Filter(
        function(filter_definition) {
          identical(
            filter_definition$column,
            selected_category
          )
        },
        row_filters
      )
      
      if (length(matching_category) == 1) {
        category_definition <-
          matching_category[[1]]
      }
    }
    
    category_value_choices <- if (
      !is.null(category_definition)
    ) {
      category_definition$choices
    } else {
      character()
    }
    
    existing_total_value <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$total_value) &&
      existing_settings$total_value %in% unname(category_value_choices)
    ) {
      existing_settings$total_value
    } else {
      ""
    }
    
    #
    # Left/right value selections.
    #
    existing_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$values) &&
      length(existing_settings$values) == 2
    ) {
      existing_settings$values
    } else {
      c("", "")
    }
    
    #
    # Additional filters exclude Year and category.
    #
    ordinary_filters <- Filter(
      function(filter_definition) {
        
        column_name <-
          filter_definition$column
        
        if (identical(
          column_name,
          year_column
        )) {
          return(FALSE)
        }
        
        if (
          nzchar(selected_category) &&
          identical(
            column_name,
            selected_category
          )
        ) {
          return(FALSE)
        }
        
        TRUE
      },
      row_filters
    )
    
    filter_inputs <- lapply(
      ordinary_filters,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "pyramid_chart_filter_",
            filter_definition$input_id
          ),
          label =
            filter_definition$label,
          choices =
            filter_definition$choices,
          selected =
            existing_filter_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      
      h4("Year"),
      
      selectInput(
        inputId =
          "pyramid_chart_year",
        label =
          year_column,
        choices =
          year_choices,
        selected =
          existing_year,
        width = "100%"
      ),
      
      tags$hr(),
      
      h4("Categories"),
      
      selectInput(
        inputId =
          "pyramid_chart_categories",
        label =
          "Category variable",
        choices = c(
          "Select a variable" = "",
          stats::setNames(
            category_variables,
            category_variables
          )
        ),
        selected =
          selected_category,
        width = "100%"
      ),
      
      if (nzchar(selected_category)) {
        
        selectInput(
          inputId = "pyramid_chart_total_value",
          label = "Total value (if any)",
          choices = c(
            "None" = "",
            category_value_choices
          ),
          selected = existing_total_value,
          width = "100%"
        )
      },
      
      tags$hr(),
      
      h4("Population values"),
      
      tags$p(
        class = "help-block",
        paste(
          "The first value is drawn on the left side of the",
          "pyramid and the second value on the right."
        )
      ),
      
      selectInput(
        inputId =
          "pyramid_chart_left_value",
        label =
          "Left-hand value",
        choices = c(
          "Select a value" = "",
          calculation_data$pivot_columns
        ),
        selected =
          existing_values[[1]],
        width = "100%"
      ),
      
      selectInput(
        inputId =
          "pyramid_chart_right_value",
        label =
          "Right-hand value",
        choices = c(
          "Select a value" = "",
          calculation_data$pivot_columns
        ),
        selected =
          existing_values[[2]],
        width = "100%"
      ),
      
      tags$hr(),
      
      h4("Additional filters"),
      
      if (length(filter_inputs) > 0) {
        tagList(
          filter_inputs
        )
      } else {
        tags$em(
          "No additional filters are available."
        )
      }
    )
  })
  
  ### Finish pyramid configuration ####
  
  observeEvent(
    input$finish_pyramid_chart_configuration,
    {
      
      chart_number <-
        active_pyramid_chart()
      
      modal_data <-
        pyramid_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      year <-
        input$pyramid_chart_year
      
      if (
        is.null(year) ||
        !nzchar(year)
      ) {
        showNotification(
          "Choose a year.",
          type = "error"
        )
        
        return()
      }
      
      categories <-
        input$pyramid_chart_categories
      
      if (
        is.null(categories) ||
        !nzchar(categories)
      ) {
        showNotification(
          "Choose a category variable.",
          type = "error"
        )
        
        return()
      }
      
      left_value <-
        input$pyramid_chart_left_value
      
      right_value <-
        input$pyramid_chart_right_value
      
      if (
        is.null(left_value) ||
        !nzchar(left_value) ||
        is.null(right_value) ||
        !nzchar(right_value)
      ) {
        showNotification(
          "Choose both pyramid values.",
          type = "error"
        )
        
        return()
      }
      
      if (identical(
        left_value,
        right_value
      )) {
        showNotification(
          paste(
            "The left-hand and right-hand values",
            "must be different."
          ),
          type = "error"
        )
        
        return()
      }
      
      total_value <- input$pyramid_chart_total_value
      
      if (is.null(total_value)) {
        total_value <- ""
      }
      
      #
      # Determine Year variable so it is not also
      # stored as an ordinary filter.
      #
      year_definitions <- Filter(
        function(filter_definition) {
          isTRUE(filter_definition$is_year)
        },
        calculation_data$row_filters
      )
      
      year_column <- if (
        length(year_definitions) > 0
      ) {
        year_definitions[[1]]$column
      } else {
        "Year"
      }
      
      selected_filters <- list()
      
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        column_name <-
          filter_definition$column
        
        if (
          identical(
            column_name,
            year_column
          ) ||
          identical(
            column_name,
            categories
          )
        ) {
          next
        }
        
        input_id <- paste0(
          "pyramid_chart_filter_",
          filter_definition$input_id
        )
        
        selected_values <- input[[
          input_id
        ]]
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          selected_filters[[
            column_name
          ]] <- as.character(
            selected_values
          )
        }
      }
      
      page_pyramid_chart_settings[[
        as.character(chart_number)
      ]] <- list(
        configured = TRUE,
        matrix =
          calculation_data$matrix,
        pivot_label =
          calculation_data$pivot_label,
        year =
          year,
        year_column =
          year_column,
        categories =
          categories,
        total_value =
          as.character(
            total_value
          ),
        values = c(
          left_value,
          right_value
        ),
        filters =
          selected_filters
      )
      
      summary_text <- paste0(
        left_value,
        " / ",
        right_value
      )
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_pyramid_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Connect the configure table buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_table_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "table"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The table data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_table_settings[[
                as.character(current_chart)
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            existing_columns <- if (
              !is.null(existing_settings) &&
              !is.null(existing_settings$columns) &&
              length(existing_settings$columns) > 0
            ) {
              existing_settings$columns
            } else {
              list(
                list(
                  heading = "",
                  source = "",
                  format = "string",
                  unit = "",
                  dp = 0,
                  comma_separator = TRUE
                )
              )
            }
            
            active_table_chart(
              current_chart
            )
            
            table_modal_columns(
              existing_columns
            )
            
            table_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure table for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose the rows used by the table, then",
                    "configure each displayed column."
                  )
                ),
                
                uiOutput(
                  "table_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_table_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render table configuration modal ####
  
  output$table_chart_configuration_ui <- renderUI({
    
    modal_data <- table_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    existing_settings <-
      modal_data$existing_settings
    
    columns <- table_modal_columns()
    
    #
    # Shared row filters.
    #
    filter_inputs <- lapply(
      calculation_data$row_filters,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "table_chart_filter_",
            filter_definition$input_id
          ),
          label =
            filter_definition$label,
          choices =
            filter_definition$choices,
          selected =
            existing_filter_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    #
    # Source choices include both row variables and
    # pivoted value columns.
    #
    row_columns <- vapply(
      calculation_data$row_filters,
      function(filter_definition) {
        filter_definition$column
      },
      character(1)
    )
    
    source_columns <- unique(
      c(
        row_columns,
        calculation_data$pivot_columns
      )
    )
    
    column_ui <- lapply(
      seq_along(columns),
      function(column_number) {
        
        column_settings <-
          columns[[column_number]]
        
        tags$div(
          class = "panel panel-default",
          
          tags$div(
            class = "panel-heading",
            
            tags$strong(
              paste(
                "Column",
                column_number
              )
            )
          ),
          
          tags$div(
            class = "panel-body",
            
            textInput(
              inputId = paste0(
                "table_chart_column_",
                column_number,
                "_heading"
              ),
              label = "Heading",
              value =
                column_settings$heading %||% "",
              width = "100%",
              placeholder =
                "Displayed column heading"
            ),
            
            selectInput(
              inputId = paste0(
                "table_chart_column_",
                column_number,
                "_source"
              ),
              label = "Source column",
              choices = c(
                "Select a source" = "",
                stats::setNames(
                  source_columns,
                  source_columns
                )
              ),
              selected =
                column_settings$source %||% "",
              width = "100%"
            ),
            
            selectInput(
              inputId = paste0(
                "table_chart_column_",
                column_number,
                "_format"
              ),
              label = "Format",
              choices = c(
                "Text" = "string",
                "Number" = "number",
                "Change" = "change",
                "Change percentage" =
                  "change_percent"
              ),
              selected =
                column_settings$format %||%
                "string",
              width = "100%"
            ),
            
            conditionalPanel(
              condition = sprintf(
                "input.table_chart_column_%d_format == 'number'",
                column_number
              ),
              
              tags$hr(),
              
              textInput(
                inputId = paste0(
                  "table_chart_column_",
                  column_number,
                  "_unit"
                ),
                label = "Unit",
                value =
                  column_settings$unit %||% "",
                width = "100%"
              ),
              
              numericInput(
                inputId = paste0(
                  "table_chart_column_",
                  column_number,
                  "_dp"
                ),
                label = "Decimal places",
                value =
                  column_settings$dp %||% 0,
                min = 0,
                width = "100%"
              ),
              
              checkboxInput(
                inputId = paste0(
                  "table_chart_column_",
                  column_number,
                  "_comma_separator"
                ),
                label = "Use comma separator",
                value = if (
                  is.null(
                    column_settings$comma_separator
                  )
                ) {
                  TRUE
                } else {
                  isTRUE(
                    column_settings$comma_separator
                  )
                }
              )
            ),
            
            
            if (length(columns) > 1) {
              actionButton(
                inputId = paste0(
                  "remove_table_chart_column_",
                  column_number
                ),
                label = "Remove column",
                icon = icon("trash"),
                class = "btn-danger btn-sm"
              )
            }
          )
        )
      }
    )
    
    tagList(
      
      h4("Rows"),
      
      tags$p(
        class = "help-block",
        paste(
          "Apply filters to choose which source rows",
          "should appear in the table."
        )
      ),
      
      if (length(filter_inputs) > 0) {
        tagList(
          filter_inputs
        )
      } else {
        tags$em(
          "No row filters are available."
        )
      },
      
      tags$hr(),
      
      h4("Columns"),
      
      tags$p(
        class = "help-block",
        paste(
          "Choose the displayed heading, source column",
          "and formatting for each table column."
        )
      ),
      
      tagList(
        column_ui
      ),
      
      actionButton(
        inputId =
          "add_table_chart_column",
        label =
          "Add another column",
        icon =
          icon("plus"),
        class =
          "btn-default"
      )
    )
  })
  
  ### Add table column ####
  
  observeEvent(
    input$add_table_chart_column,
    {
      
      columns <- table_modal_columns()
      
      #
      # First capture the current inputs before the
      # modal UI is rebuilt.
      #
      for (
        column_number in
        seq_along(columns)
      ) {
        
        columns[[column_number]] <- list(
          heading = input[[
            paste0(
              "table_chart_column_",
              column_number,
              "_heading"
            )
          ]] %||% "",
          
          source = input[[
            paste0(
              "table_chart_column_",
              column_number,
              "_source"
            )
          ]] %||% "",
          
          format = input[[
            paste0(
              "table_chart_column_",
              column_number,
              "_format"
            )
          ]] %||% "string",
          
          unit = input[[
            paste0(
              "table_chart_column_",
              column_number,
              "_unit"
            )
          ]] %||% "",
          
          dp = input[[
            paste0(
              "table_chart_column_",
              column_number,
              "_dp"
            )
          ]] %||% 0,
          
          comma_separator = isTRUE(
            input[[
              paste0(
                "table_chart_column_",
                column_number,
                "_comma_separator"
              )
            ]]
          )
        )
      }
      
      columns[[
        length(columns) + 1
      ]] <- list(
        heading = "",
        source = "",
        format = "string",
        unit = "",
        dp = 0,
        comma_separator = TRUE
      )
      
      table_modal_columns(
        columns
      )
    },
    ignoreInit = TRUE
  )
  
  ### Remove table columns ####
  
  lapply(
    seq_len(12),
    function(column_number) {
      
      local({
        
        current_column <-
          column_number
        
        observeEvent(
          input[[
            paste0(
              "remove_table_chart_column_",
              current_column
            )
          ]],
          {
            
            columns <-
              table_modal_columns()
            
            if (
              length(columns) <= 1 ||
              current_column >
              length(columns)
            ) {
              return()
            }
            
            #
            # Capture all current values first.
            #
            for (
              i in
              seq_along(columns)
            ) {
              
              columns[[i]] <- list(
                heading = input[[
                  paste0(
                    "table_chart_column_",
                    i,
                    "_heading"
                  )
                ]] %||% "",
                
                source = input[[
                  paste0(
                    "table_chart_column_",
                    i,
                    "_source"
                  )
                ]] %||% "",
                
                format = input[[
                  paste0(
                    "table_chart_column_",
                    i,
                    "_format"
                  )
                ]] %||% "string",
                
                unit = input[[
                  paste0(
                    "table_chart_column_",
                    i,
                    "_unit"
                  )
                ]] %||% "",
                
                dp = input[[
                  paste0(
                    "table_chart_column_",
                    i,
                    "_dp"
                  )
                ]] %||% 0,
                
                comma_separator = isTRUE(
                  input[[
                    paste0(
                      "table_chart_column_",
                      i,
                      "_comma_separator"
                    )
                  ]]
                )
              )
            }
            
            columns <-
              columns[-current_column]
            
            table_modal_columns(
              columns
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Finish table configuration ####
  
  observeEvent(
    input$finish_table_chart_configuration,
    {
      
      chart_number <-
        active_table_chart()
      
      modal_data <-
        table_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      columns <-
        table_modal_columns()
      
      if (length(columns) == 0) {
        showNotification(
          "Configure at least one table column.",
          type = "error"
        )
        
        return()
      }
      
      configured_columns <- list()
      
      for (
        column_number in
        seq_along(columns)
      ) {
        
        heading <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_heading"
          )
        ]]
        
        source <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_source"
          )
        ]]
        
        format <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_format"
          )
        ]]
        
        unit <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_unit"
          )
        ]]
        
        dp <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_dp"
          )
        ]]
        
        comma_separator <- input[[
          paste0(
            "table_chart_column_",
            column_number,
            "_comma_separator"
          )
        ]]
        
        if (
          is.null(heading) ||
          !nzchar(trimws(heading))
        ) {
          showNotification(
            paste(
              "Enter a heading for column",
              column_number
            ),
            type = "error"
          )
          
          return()
        }
        
        if (
          is.null(source) ||
          !nzchar(source)
        ) {
          showNotification(
            paste(
              "Choose a source for column",
              column_number
            ),
            type = "error"
          )
          
          return()
        }
        
        if (
          is.null(format) ||
          !format %in% c(
            "string",
            "number",
            "change",
            "change_percent"
          )
        ) {
          format <- "string"
        }
        
        configured_columns[[column_number]] <- list(
          heading =
            trimws(heading),
          source =
            source,
          format =
            format,
          unit =
            unit %||% "",
          dp =
            dp %||% 0,
          comma_separator =
            isTRUE(
              comma_separator
            )
        )
      }
      
      #
      # Prevent duplicate displayed headings because
      # object keys in table_data must be unique.
      #
      headings <- vapply(
        configured_columns,
        function(column) {
          column$heading
        },
        character(1)
      )
      
      if (anyDuplicated(headings)) {
        showNotification(
          "Table column headings must be unique.",
          type = "error"
        )
        
        return()
      }
      
      selected_filters <- list()
      
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        input_id <- paste0(
          "table_chart_filter_",
          filter_definition$input_id
        )
        
        selected_values <-
          input[[
            input_id
          ]]
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          selected_filters[[
            filter_definition$column
          ]] <- as.character(
            selected_values
          )
        }
      }
      
      page_table_settings[[
        as.character(chart_number)
      ]] <- list(
        configured = TRUE,
        matrix =
          calculation_data$matrix,
        pivot_label =
          calculation_data$pivot_label,
        filters =
          selected_filters,
        columns =
          configured_columns
      )
      
      table_modal_columns(
        configured_columns
      )
      
      summary_text <- paste0(
        length(configured_columns),
        if (
          length(configured_columns) == 1
        ) {
          " column configured"
        } else {
          " columns configured"
        }
      )
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_table_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Connect the configure map buttons ####
  
  lapply(
    seq_len(3),
    function(chart_number) {
      
      local({
        
        current_chart <- chart_number
        
        observeEvent(
          input[[
            paste0(
              "configure_page_chart_map_",
              current_chart
            )
          ]],
          {
            
            req(folder())
            req(selected_page_design())
            
            matrix <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_matrix"
              )
            ]]
            
            req(matrix)
            req(nzchar(matrix))
            
            chart_type <- input[[
              paste0(
                "page_chart_",
                current_chart,
                "_type"
              )
            ]]
            
            req(
              identical(
                chart_type,
                "map"
              )
            )
            
            calculation_data <- tryCatch(
              read_card_calculation_data(
                project_root = folder(),
                matrix = matrix
              ),
              error = function(error) {
                
                showNotification(
                  paste(
                    "The map data could not be loaded:",
                    conditionMessage(error)
                  ),
                  type = "error",
                  duration = NULL
                )
                
                NULL
              }
            )
            
            req(calculation_data)
            
            existing_settings <-
              page_map_chart_settings[[
                as.character(current_chart)
              ]]
            
            if (
              !is.null(existing_settings) &&
              !identical(
                existing_settings$matrix,
                matrix
              )
            ) {
              existing_settings <- NULL
            }
            
            active_map_chart(
              current_chart
            )
            
            map_chart_data(
              list(
                calculation_data =
                  calculation_data,
                existing_settings =
                  existing_settings
              )
            )
            
            showModal(
              modalDialog(
                title = paste(
                  "Configure map for chart",
                  current_chart
                ),
                
                tags$p(
                  paste(
                    "Choose a supported geography and",
                    "the numeric value used to shade the map."
                  )
                ),
                
                uiOutput(
                  "map_chart_configuration_ui"
                ),
                
                footer = tagList(
                  modalButton(
                    "Cancel"
                  ),
                  
                  actionButton(
                    inputId =
                      "finish_map_chart_configuration",
                    label = "Done",
                    class = "btn-primary"
                  )
                ),
                
                size = "l",
                easyClose = FALSE
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    }
  )
  
  ### Render map configuration modal ####
  
  output$map_chart_configuration_ui <- renderUI({
    
    modal_data <- map_chart_data()
    
    req(modal_data)
    
    calculation_data <-
      modal_data$calculation_data
    
    existing_settings <-
      modal_data$existing_settings
    
    row_filters <-
      calculation_data$row_filters
    
    row_variable_names <- vapply(
      row_filters,
      function(filter_definition) {
        filter_definition$column
      },
      character(1)
    )
    
    #
    # Only show geography types supported by loadShapes()
    # which are present as either a row variable or
    # the pivoted variable.
    #
    available_areas <- intersect(
      map_area_types,
      unique(
        c(
          row_variable_names,
          calculation_data$pivot_label
        )
      )
    )
    
    existing_area <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$area) &&
      existing_settings$area %in%
      available_areas
    ) {
      existing_settings$area
    } else {
      ""
    }
    
    selected_area <-
      input$map_chart_area
    
    if (
      is.null(selected_area) ||
      !selected_area %in%
      available_areas
    ) {
      selected_area <-
        existing_area
    }
    
    #
    # Find the possible values for the selected
    # geographic variable.
    #
    area_definition <- NULL
    
    if (nzchar(selected_area)) {
      
      matching_area <- Filter(
        function(filter_definition) {
          identical(
            filter_definition$column,
            selected_area
          )
        },
        row_filters
      )
      
      if (length(matching_area) == 1) {
        area_definition <-
          matching_area[[1]]
      }
    }
    
    area_value_choices <- if (
      !is.null(area_definition)
    ) {
      area_definition$choices
    } else {
      character()
    }
    
    existing_area_values <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$area_values)
    ) {
      existing_settings$area_values
    } else {
      character()
    }
    
    existing_value <- if (
      !is.null(existing_settings) &&
      !is.null(existing_settings$value)
    ) {
      existing_settings$value
    } else {
      ""
    }
    
    #
    # Additional filters should exclude the geographic
    # variable because it has its own control above.
    #
    ordinary_filters <- Filter(
      function(filter_definition) {
        
        if (
          nzchar(selected_area) &&
          identical(
            filter_definition$column,
            selected_area
          )
        ) {
          return(FALSE)
        }
        
        TRUE
      },
      row_filters
    )
    
    filter_inputs <- lapply(
      ordinary_filters,
      function(filter_definition) {
        
        existing_filter_values <- character()
        
        if (
          !is.null(existing_settings) &&
          !is.null(existing_settings$filters) &&
          !is.null(
            existing_settings$filters[[
              filter_definition$column
            ]]
          )
        ) {
          existing_filter_values <-
            existing_settings$filters[[
              filter_definition$column
            ]]
        }
        
        selectizeInput(
          inputId = paste0(
            "map_chart_filter_",
            filter_definition$input_id
          ),
          label =
            filter_definition$label,
          choices =
            filter_definition$choices,
          selected =
            existing_filter_values,
          multiple = TRUE,
          options = list(
            plugins = list(
              "remove_button"
            ),
            placeholder = "No filter"
          ),
          width = "100%"
        )
      }
    )
    
    tagList(
      
      h4("Geography"),
      
      if (length(available_areas) == 0) {
        
        tags$div(
          class = "alert alert-warning",
          paste(
            "This Data Portal table does not contain",
            "a geography supported by the map template."
          )
        )
        
      } else {
        
        selectInput(
          inputId =
            "map_chart_area",
          label =
            "Area",
          choices = c(
            "Select a geography" = "",
            stats::setNames(
              available_areas,
              available_areas
            )
          ),
          selected =
            selected_area,
          width = "100%"
        )
      },
      
      tags$hr(),
      
      if (
        nzchar(selected_area) &&
        !identical(
          selected_area,
          calculation_data$pivot_label
        )
      ) {
        
        tagList(
          
          h4("Value"),
          
          selectInput(
            inputId =
              "map_chart_value",
            label =
              calculation_data$pivot_label,
            choices = c(
              "Select a value" = "",
              calculation_data$pivot_columns
            ),
            selected =
              existing_value,
            width = "100%"
          )
        )
      },
      
      tags$hr(),
      
      h4("Label format"),
      
      textInput(
        inputId = "map_unit",
        label = "Unit",
        value = "",
        width = "100%"
      ),
      
      numericInput(
        inputId = "map_dp",
        label = "Number of decimal places",
        value = 0,
        min = 0,
        width = "100%"
      ),
      
      tags$hr(),
      
      h4("Additional filters"),
      
      tags$p(
        class = "help-block",
        if (
          identical(
            selected_area,
            calculation_data$pivot_label
          )
        ) {
          paste(
            "Select one value for each filter",
            "to identify the row containing",
            "the geographic values."
          )
        } else {
          "Leave a filter blank to include all values."
        }
      ),
      
      if (length(filter_inputs) > 0) {
        tagList(
          filter_inputs
        )
      } else {
        tags$em(
          "No additional filters are available."
        )
      }
    )
  })
  
  ### Finish map configuration ####
  
  observeEvent(
    input$finish_map_chart_configuration,
    {
      
      chart_number <-
        active_map_chart()
      
      modal_data <-
        map_chart_data()
      
      req(chart_number)
      req(modal_data)
      
      calculation_data <-
        modal_data$calculation_data
      
      area <-
        input$map_chart_area
      
      if (
        is.null(area) ||
        !nzchar(area)
      ) {
        showNotification(
          "Choose a geographic area.",
          type = "error"
        )
        
        return()
      }
      
      #
      # Determine whether geography is stored as a
      # row variable or as pivoted columns.
      #
      area_source <- if (
        identical(
          area,
          calculation_data$pivot_label
        )
      ) {
        "pivot"
      } else {
        "row"
      }
      
      if (identical(area_source, "pivot")) {
        
        value <- "Value"
        
      } else {
        
        value <- input$map_chart_value
        
        if (
          is.null(value) ||
          !nzchar(value)
        ) {
          showNotification(
            "Choose the value used to shade the map.",
            type = "error"
          )
          
          return()
        }
      }
      
      unit <- input$map_unit
      dp <- input$map_dp
      
      selected_filters <- list()
      
      for (
        filter_definition in
        calculation_data$row_filters
      ) {
        
        column_name <-
          filter_definition$column
        
        if (identical(
          column_name,
          area
        )) {
          next
        }
        
        input_id <- paste0(
          "map_chart_filter_",
          filter_definition$input_id
        )
        
        selected_values <-
          input[[input_id]]
        
        #
        # Pivoted geography requires a single value
        # from each row variable.
        #
        if (
          identical(area_source, "pivot") &&
          (
            is.null(selected_values) ||
            length(selected_values) != 1 ||
            anyNA(selected_values) ||
            !nzchar(selected_values)
          )
        ) {
          
          showNotification(
            paste0(
              "Choose exactly one value for ",
              filter_definition$label,
              " when geography is pivoted."
            ),
            type = "error"
          )
          
          return()
        }
        
        if (
          !is.null(selected_values) &&
          length(selected_values) > 0
        ) {
          selected_filters[[
            column_name
          ]] <- as.character(
            selected_values
          )
        }
      }
      
      page_map_chart_settings[[
        as.character(chart_number)
      ]] <- list(
        configured = TRUE,
        matrix =
          calculation_data$matrix,
        pivot_label =
          calculation_data$pivot_label,
        area =
          area,
        value =
          value,
        unit = unit,
        dp = dp,
        filters =
          selected_filters
      )
      
      summary_text <- paste0(
        area,
        " / ",
        value
      )
      
      summary_input_id <- paste0(
        "page_chart_",
        chart_number,
        "_map_data_summary"
      )
      
      shinyjs::runjs(
        sprintf(
          "$('#%s').val(%s);",
          summary_input_id,
          jsonlite::toJSON(
            summary_text,
            auto_unbox = TRUE
          )
        )
      )
      
      removeModal()
    },
    ignoreInit = TRUE
  )
  
  ### Info box editor ####
  output$page_info_boxes_editor <- renderUI({
    
    req(
      folder(),
      selected_page_design()
    )
    
    current_values <- read_page_info_boxes(
      project_root = folder(),
      page_href = selected_page_design()
    )
    
    
    
    tags$div(
      
      tags$hr(),
      
      tags$h3(
        "Info boxes"
      ),
      
      tags$div(
        class = "panel-body",
        
        tags$div(
          class = "alert alert-info",
          
          tags$p(
            style = "margin-bottom: 0;",
            paste(
              "Enter the HTML displayed in the three information boxes",
              "at the bottom of this page."
            )
          )
        ),
        
        textAreaInput(
          inputId = "page_info_definitions",
          label = "Definitions",
          value = current_values$definitions,
          rows = 8,
          width = "100%",
          placeholder = "<p>Enter definitions and supporting information...</p>"
        ),
        
        textAreaInput(
          inputId = "page_info_source",
          label = "Source",
          value = current_values$source,
          rows = 8,
          width = "100%",
          placeholder = "<p>Enter source information...</p>"
        ),
        
        textAreaInput(
          inputId = "page_info_meaning",
          label = "What does the data mean?",
          value = current_values$meaning,
          rows = 8,
          width = "100%",
          placeholder = "<p>Enter explanatory information...</p>"
        ),
        
        tags$small(
          class = "help-block",
          paste(
            "HTML is written directly into the populateInfoBoxes()",
            "template literals in the page JavaScript."
          )
        ),
        
        actionButton(
          inputId = "save_page_info_boxes",
          label = "Save info boxes",
          icon = icon("save"),
          class = "btn-primary"
        )
      )
    )
  })
  
  ### Save info box ####
  observeEvent(
    input$save_page_info_boxes,
    {
      
      req(
        folder(),
        selected_page_design()
      )
      
      definitions <- input$page_info_definitions
      source <- input$page_info_source
      meaning <- input$page_info_meaning
      
      if (is.null(definitions)) {
        definitions <- ""
      }
      
      if (is.null(source)) {
        source <- ""
      }
      
      if (is.null(meaning)) {
        meaning <- ""
      }
      
      tryCatch(
        {
          
          update_page_info_boxes_js(
            project_root = folder(),
            page_href = selected_page_design(),
            definitions = definitions,
            source = source,
            meaning = meaning
          )
          
          showNotification(
            "Info boxes updated.",
            type = "message"
          )
        },
        error = function(error) {
          
          showNotification(
            paste(
              "Info boxes could not be updated:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
        }
      )
    },
    ignoreInit = TRUE
  )
  
  ## User notes tab ####
  observeEvent(
    input$save_user_notes,
    {
      
      req(folder())
      
      tryCatch(
        {
          update_user_notes_html(
            project_root = folder(),
            user_html = input$user_notes_html
          )
          
          showNotification(
            "User notes updated.",
            type = "message"
          )
        },
        error = function(error) {
          showNotification(
            paste(
              "User notes could not be updated:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
        }
      )
    },
    ignoreInit = TRUE
  )
  
  ## Custom varibale UI ####
  
  output$custom_variable_classification_ui <- renderUI({
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    csv_data <- import_data$data
    
    variable_names <- names(
      csv_data
    )
    
    variable_types <- if (
      !is.null(import_data$variable_types)
    ) {
      import_data$variable_types
    } else {
      import_data$suggested_types
    }
    
    tagList(
      
      lapply(
        seq_along(
          variable_names
        ),
        function(index) {
          
          variable_name <-
            variable_names[[index]]
          
          values <-
            csv_data[[
              variable_name
            ]]
          
          sample_values <- unique(
            as.character(
              values[
                !is.na(values)
              ]
            )
          )
          
          sample_values <- head(
            sample_values,
            3
          )
          
          sample_text <- if (
            length(sample_values) > 0
          ) {
            paste(
              sample_values,
              collapse = ", "
            )
          } else {
            "No non-missing values"
          }
          
          tags$div(
            class = "well well-sm",
            
            fluidRow(
              
              column(
                width = 7,
                
                tags$strong(
                  variable_name
                ),
                
                tags$div(
                  class = "help-block",
                  paste0(
                    "Example values: ",
                    sample_text
                  )
                )
              ),
              
              column(
                width = 5,
                
                selectInput(
                  inputId = paste0(
                    "custom_variable_type_",
                    index
                  ),
                  label = "Type",
                  choices = c(
                    "Categorical" =
                      "categorical",
                    "Geography" =
                      "geography",
                    "Date / time" =
                      "date",
                    "Numeric" =
                      "numeric"
                  ),
                  selected =
                    variable_types[[
                      variable_name
                    ]],
                  width = "100%"
                )
              )
            )
          )
        }
      )
    )
  })
  
  observeEvent(
    input$continue_custom_variable_classification,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      variable_names <- names(
        import_data$data
      )
      
      selected_types <- vapply(
        seq_along(
          variable_names
        ),
        function(index) {
          
          selected_type <- input[[
            paste0(
              "custom_variable_type_",
              index
            )
          ]]
          
          if (
            is.null(selected_type) ||
            !selected_type %in% c(
              "categorical",
              "geography",
              "date",
              "numeric"
            )
          ) {
            return("")
          }
          
          selected_type
        },
        character(1)
      )
      
      names(selected_types) <-
        variable_names
      
      if (any(!nzchar(
        selected_types
      ))) {
        showNotification(
          "Classify every variable before continuing.",
          type = "error"
        )
        
        return()
      }
      
      numeric_columns <- names(
        selected_types[
          selected_types == "numeric"
        ]
      )
      
      if (length(numeric_columns) == 0) {
        showNotification(
          paste(
            "At least one variable must be classified as Numeric.",
            "Numeric variables contain the values used in dashboard calculations."
          ),
          type = "error"
        )
        
        return()
      }
      
      import_data$variable_types <-
        selected_types
      
      import_data$numeric_columns <-
        numeric_columns
      
      pending_custom_import(
        import_data
      )
      
      showNotification(
        paste0(
          length(numeric_columns),
          if (
            length(numeric_columns) == 1
          ) {
            " numeric column will be grouped under Values."
          } else {
            " numeric columns will be grouped under Values."
          }
        ),
        type = "message"
      )
      
      categorical_columns <- names(
        selected_types[
          selected_types == "categorical"
        ]
      )
      
      category_orders <- custom_category_orders()
      
      for (column_name in categorical_columns) {
        
        if (is.null(category_orders[[column_name]])) {
          
          values <- as.character(
            import_data$data[[column_name]]
          )
          
          values <- values[
            !is.na(values) &
              nzchar(trimws(values))
          ]
          
          category_orders[[column_name]] <- unique(
            values
          )
        }
      }
      
      category_orders <- category_orders[
        names(category_orders) %in%
          categorical_columns
      ]
      
      custom_category_orders(
        category_orders
      )
      
      show_custom_category_order_modal()
    },
    ignoreInit = TRUE
  )
  
  show_custom_category_order_modal <- function() {
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    categorical_columns <- names(
      import_data$variable_types[
        import_data$variable_types == "categorical"
      ]
    )
    
    if (length(categorical_columns) == 0) {
      show_custom_date_configuration_modal()
      return()
    }
    
    showModal(
      modalDialog(
        title = "Order categorical values",
        
        tags$p(
          paste(
            "Set the order in which categorical values should",
            "appear in filters, charts and metadata."
          )
        ),
        
        tags$p(
          class = "help-block",
          paste(
            "Values initially appear in the order in which",
            "they first occur in the CSV."
          )
        ),
        
        uiOutput(
          "custom_category_order_ui"
        ),
        
        footer = tagList(
          actionButton(
            inputId = "back_custom_category_order",
            label = "Back"
          ),
          
          actionButton(
            inputId = "continue_custom_category_order",
            label = "Continue",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  output$custom_category_order_ui <- renderUI({
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    category_orders <- custom_category_orders()
    
    categorical_columns <- names(
      import_data$variable_types[
        import_data$variable_types == "categorical"
      ]
    )
    
    tagList(
      lapply(
        categorical_columns,
        function(column_name) {
          
          values <- category_orders[[
            column_name
          ]]
          
          tags$div(
            class = "panel panel-default",
            
            tags$div(
              class = "panel-heading",
              
              tags$strong(
                column_name
              )
            ),
            
            tags$div(
              class = "panel-body",
              
              lapply(
                seq_along(values),
                function(index) {
                  
                  fluidRow(
                    
                    column(
                      width = 2,
                      
                      tags$strong(
                        index
                      )
                    ),
                    
                    column(
                      width = 7,
                      
                      tags$span(
                        values[[index]]
                      )
                    ),
                    
                    column(
                      width = 3,
                      
                      actionButton(
                        inputId = paste0(
                          "custom_category_up_",
                          make.names(
                            column_name
                          ),
                          "_",
                          index
                        ),
                        label = NULL,
                        icon = icon(
                          "arrow-up"
                        ),
                        class = "btn-default btn-sm",
                        disabled = index == 1
                      ),
                      
                      actionButton(
                        inputId = paste0(
                          "custom_category_down_",
                          make.names(
                            column_name
                          ),
                          "_",
                          index
                        ),
                        label = NULL,
                        icon = icon(
                          "arrow-down"
                        ),
                        class = "btn-default btn-sm",
                        disabled =
                          index == length(values)
                      )
                    )
                  )
                }
              )
            )
          )
        }
      )
    )
  })
  
  observe({
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    category_orders <- custom_category_orders()
    
    categorical_columns <- names(
      import_data$variable_types[
        import_data$variable_types == "categorical"
      ]
    )
    
    for (column_name in categorical_columns) {
      
      values <- category_orders[[
        column_name
      ]]
      
      for (index in seq_along(values)) {
        
        local({
          
          current_column <- column_name
          current_index <- index
          
          safe_column <- make.names(
            current_column
          )
          
          up_id <- paste0(
            "custom_category_up_",
            safe_column,
            "_",
            current_index
          )
          
          down_id <- paste0(
            "custom_category_down_",
            safe_column,
            "_",
            current_index
          )
          
          observeEvent(
            input[[up_id]],
            {
              
              if (current_index <= 1) {
                return()
              }
              
              orders <- custom_category_orders()
              
              current_values <- orders[[
                current_column
              ]]
              
              swap_index <- current_index - 1
              
              current_values[
                c(
                  swap_index,
                  current_index
                )
              ] <- current_values[
                c(
                  current_index,
                  swap_index
                )
              ]
              
              orders[[
                current_column
              ]] <- current_values
              
              custom_category_orders(
                orders
              )
            },
            ignoreInit = TRUE
          )
          
          observeEvent(
            input[[down_id]],
            {
              
              orders <- custom_category_orders()
              
              current_values <- orders[[
                current_column
              ]]
              
              if (
                current_index >=
                length(current_values)
              ) {
                return()
              }
              
              swap_index <- current_index + 1
              
              current_values[
                c(
                  current_index,
                  swap_index
                )
              ] <- current_values[
                c(
                  swap_index,
                  current_index
                )
              ]
              
              orders[[
                current_column
              ]] <- current_values
              
              custom_category_orders(
                orders
              )
            },
            ignoreInit = TRUE
          )
        })
      }
    }
  })
  
  observeEvent(
    input$back_custom_category_order,
    {
      removeModal()
      
      show_custom_variable_classification_modal()
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$continue_custom_category_order,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      category_orders <- custom_category_orders()
      
      import_data$category_orders <-
        category_orders
      
      pending_custom_import(
        import_data
      )
      
      removeModal()
      
      show_custom_date_configuration_modal()
    },
    ignoreInit = TRUE
  )
  
  show_custom_date_configuration_modal <- function() {
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    date_columns <- names(
      import_data$variable_types[
        import_data$variable_types == "date"
      ]
    )
    
    if (length(date_columns) == 0) {
      show_custom_geography_configuration_modal()
      return()
    }
    
    showModal(
      modalDialog(
        title = "Configure date variables",
        
        tags$p(
          paste(
            "For each date variable, select how frequently",
            "the data is reported."
          )
        ),
        
        tagList(
          lapply(
            seq_along(date_columns),
            function(index) {
              
              column_name <- date_columns[[index]]
              
              tags$div(
                class = "panel panel-default",
                
                tags$div(
                  class = "panel-heading",
                  
                  tags$strong(
                    column_name
                  )
                ),
                
                tags$div(
                  class = "panel-body",
                  
                  selectInput(
                    inputId = paste0(
                      "custom_date_frequency_",
                      index
                    ),
                    label = "Frequency",
                    choices = c(
                      "Yearly" = "yearly",
                      "Quarterly" = "quarterly",
                      "Monthly" = "monthly",
                      "Weekly" = "weekly"
                    ),
                    selected = suggest_custom_date_frequency(
                      column_name
                    ),
                    width = "100%"
                  )
                )
              )
            }
          )
        ),
        
        footer = tagList(
          actionButton(
            inputId = "back_custom_date_configuration",
            label = "Back"
          ),
          
          actionButton(
            inputId = "continue_custom_date_configuration",
            label = "Continue",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  observeEvent(
    input$back_custom_date_configuration,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      variable_types <- import_data$variable_types
      
      removeModal()
      
      if (any(
        variable_types == "categorical"
      )) {
        
        show_custom_category_order_modal()
        
      } else {
        
        show_custom_variable_classification_modal()
      }
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$continue_custom_date_configuration,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      date_columns <- names(
        import_data$variable_types[
          import_data$variable_types == "date"
        ]
      )
      
      date_frequencies <- vapply(
        seq_along(
          date_columns
        ),
        function(index) {
          
          selected_frequency <- input[[
            paste0(
              "custom_date_frequency_",
              index
            )
          ]]
          
          if (
            is.null(selected_frequency) ||
            !selected_frequency %in% c(
              "yearly",
              "quarterly",
              "monthly",
              "weekly"
            )
          ) {
            return("")
          }
          
          selected_frequency
        },
        character(1)
      )
      
      names(date_frequencies) <-
        date_columns
      
      if (any(!nzchar(
        date_frequencies
      ))) {
        showNotification(
          "Choose a frequency for every Date / time variable.",
          type = "error"
        )
        
        return()
      }
      
      import_data$date_frequencies <-
        date_frequencies
      
      pending_custom_import(
        import_data
      )
      
      showNotification(
        "Date / time configuration saved.",
        type = "message"
      )
      
      removeModal()
      
      show_custom_geography_configuration_modal()
    },
    ignoreInit = TRUE
  )
  
  show_custom_geography_configuration_modal <- function() {
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    geography_columns <- names(
      import_data$variable_types[
        import_data$variable_types == "geography"
      ]
    )
    
    if (length(geography_columns) == 0) {
      show_custom_import_review_modal()
      return()
    }
    
    showModal(
      modalDialog(
        title = "Configure geography variables",
        
        tags$p(
          paste(
            "For each geography variable, select the",
            "geography type represented by the codes in the CSV."
          )
        ),
        
        tagList(
          lapply(
            seq_along(geography_columns),
            function(index) {
              
              column_name <- geography_columns[[index]]
              
              tags$div(
                class = "panel panel-default",
                
                tags$div(
                  class = "panel-heading",
                  
                  tags$strong(
                    column_name
                  )
                ),
                
                tags$div(
                  class = "panel-body",
                  
                  selectInput(
                    inputId = paste0(
                      "custom_geography_type_",
                      index
                    ),
                    label = "Geography type",
                    choices = custom_geography_choices(),
                    selected = suggest_custom_geography_type(
                      import_data$data[[column_name]]
                    ),
                    width = "100%"
                  )
                )
              )
            }
          )
        ),
        
        footer = tagList(
          actionButton(
            inputId = "back_custom_geography_configuration",
            label = "Back"
          ),
          
          actionButton(
            inputId = "continue_custom_geography_configuration",
            label = "Continue",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  observeEvent(
    input$back_custom_geography_configuration,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      variable_types <- import_data$variable_types
      
      removeModal()
      
      if (any(
        variable_types == "date"
      )) {
        
        show_custom_date_configuration_modal()
        
      } else if (any(
        variable_types == "categorical"
      )) {
        
        show_custom_category_order_modal()
        
      } else {
        
        show_custom_variable_classification_modal()
      }
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$continue_custom_geography_configuration,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      
      geography_columns <- names(
        import_data$variable_types[
          import_data$variable_types == "geography"
        ]
      )
      
      lookup <- read_custom_geography_lookup()
      
      selected_geography_types <- vapply(
        seq_along(
          geography_columns
        ),
        function(index) {
          
          selected_type <- input[[
            paste0(
              "custom_geography_type_",
              index
            )
          ]]
          
          if (
            is.null(selected_type) ||
            !selected_type %in% c(
              "AA",
              "AA2024",
              "LGD2014",
              "HSCT"
            )
          ) {
            return("")
          }
          
          selected_type
        },
        character(1)
      )
      
      names(selected_geography_types) <-
        geography_columns
      
      if (any(!nzchar(
        selected_geography_types
      ))) {
        showNotification(
          "Choose a geography type for every geography variable.",
          type = "error"
        )
        
        return()
      }
      
      ni_codes <- lookup$geography_code[
        lookup$geography_type == "NI"
      ]
      
      for (column_name in geography_columns) {
        
        geography_type <-
          selected_geography_types[[
            column_name
          ]]
        
        valid_codes <- c(
          lookup$geography_code[
            lookup$geography_type ==
              geography_type
          ],
          ni_codes
        )
        
        csv_codes <- unique(
          trimws(
            as.character(
              import_data$data[[
                column_name
              ]]
            )
          )
        )
        
        csv_codes <- csv_codes[
          !is.na(csv_codes) &
            nzchar(csv_codes)
        ]
        
        invalid_codes <- setdiff(
          csv_codes,
          valid_codes
        )
        
        if (length(invalid_codes) > 0) {
          showNotification(
            paste0(
              "The geography variable '",
              column_name,
              "' contains codes that are not valid for the selected geography type: ",
              paste(
                invalid_codes,
                collapse = ", "
              )
            ),
            type = "error",
            duration = NULL
          )
          
          return()
        }
      }
      
      import_data$geography_types <-
        selected_geography_types
      
      pending_custom_import(
        import_data
      )
      
      pending_custom_import(
        import_data
      )
      
      removeModal()
      
      show_custom_import_review_modal()
    },
    ignoreInit = TRUE
  )
  
  show_custom_import_review_modal <- function() {
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    showModal(
      modalDialog(
        title = paste0(
          "Review import - ",
          import_data$dataset_name
        ),
        
        tags$p(
          paste(
            "Review the dataset configuration below before importing it",
            "into the dashboard."
          )
        ),
        
        uiOutput(
          "custom_import_review_ui"
        ),
        
        footer = tagList(
          actionButton(
            inputId = "back_custom_import_review",
            label = "Back"
          ),
          
          actionButton(
            inputId = "confirm_custom_import",
            label = "Import dataset",
            class = "btn-primary"
          )
        ),
        
        size = "l",
        easyClose = FALSE
      )
    )
  }
  
  
  output$custom_import_review_ui <- renderUI({
    
    import_data <- pending_custom_import()
    
    req(import_data)
    
    variable_types <- import_data$variable_types
    
    categorical_columns <- names(
      variable_types[
        variable_types == "categorical"
      ]
    )
    
    date_columns <- names(
      variable_types[
        variable_types == "date"
      ]
    )
    
    geography_columns <- names(
      variable_types[
        variable_types == "geography"
      ]
    )
    
    numeric_columns <- names(
      variable_types[
        variable_types == "numeric"
      ]
    )
    
    geography_choices <-
      custom_geography_choices()
    
    geography_labels <- stats::setNames(
      names(geography_choices),
      unname(geography_choices)
    )
    
    variable_rows <- lapply(
      names(variable_types),
      function(column_name) {
        
        variable_type <-
          variable_types[[column_name]]
        
        detail <- switch(
          variable_type,
          
          categorical = {
            
            values <- import_data$category_orders[[
              column_name
            ]]
            
            paste0(
              length(values),
              if (length(values) == 1) {
                " category"
              } else {
                " categories"
              },
              ": ",
              paste(
                values,
                collapse = ", "
              )
            )
          },
          
          date = {
            
            frequency <- import_data$date_frequencies[[
              column_name
            ]]
            
            frequency_labels <- c(
              yearly = "Yearly",
              quarterly = "Quarterly",
              monthly = "Monthly",
              weekly = "Weekly"
            )
            
            unname(
              frequency_labels[[
                frequency
              ]]
            )
          },
          
          geography = {
            
            geography_type <- import_data$geography_types[[
              column_name
            ]]
            
            unname(
              geography_labels[[
                geography_type
              ]]
            )
          },
          
          numeric = {
            "Grouped under Values"
          },
          
          ""
        )
        
        tags$tr(
          tags$td(
            column_name
          ),
          tags$td(
            switch(
              variable_type,
              categorical = "Categorical",
              date = "Date / time",
              geography = "Geography",
              numeric = "Numeric",
              variable_type
            )
          ),
          tags$td(
            detail
          )
        )
      }
    )
    
    tagList(
      
      tags$div(
        class = "panel panel-default",
        
        tags$div(
          class = "panel-heading",
          tags$strong(
            "Dataset"
          )
        ),
        
        tags$div(
          class = "panel-body",
          
          tags$p(
            tags$strong("Short name: "),
            import_data$dataset_name
          ),
          
          tags$p(
            tags$strong("Title: "),
            import_data$dataset_title
          ),
          
          tags$p(
            tags$strong("Updated: "),
            import_data$updated
          ),
          
          tags$p(
            style = "margin-bottom: 0;",
            tags$strong("Source file: "),
            import_data$original_filename
          )
        )
      ),
      
      tags$div(
        class = "panel panel-default",
        
        tags$div(
          class = "panel-heading",
          tags$strong(
            "Variables"
          )
        ),
        
        tags$div(
          class = "panel-body",
          
          tags$table(
            class = "table table-striped table-condensed",
            
            tags$thead(
              tags$tr(
                tags$th("Variable"),
                tags$th("Type"),
                tags$th("Configuration")
              )
            ),
            
            tags$tbody(
              variable_rows
            )
          ),
          
          tags$p(
            class = "help-block",
            style = "margin-bottom: 0;",
            paste0(
              length(numeric_columns),
              if (length(numeric_columns) == 1) {
                " numeric column will be grouped"
              } else {
                " numeric columns will be grouped"
              },
              ' under the synthetic "Values" variable.'
            )
          )
        )
      )
    )
  })
  
  
  observeEvent(
    input$back_custom_import_review,
    {
      
      removeModal()
      
      show_custom_geography_configuration_modal()
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    input$confirm_custom_import,
    {
      
      import_data <- pending_custom_import()
      
      req(import_data)
      req(folder())
      
      metadata <- tryCatch(
        build_custom_dataset_metadata(
          import_data
        ),
        error = function(error) {
          
          showNotification(
            paste(
              "Could not build dataset metadata:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
          
          NULL
        }
      )
      
      if (is.null(metadata)) {
        return()
      }
      
      dataset_name <- import_data$dataset_name
      
      data_dir <- file.path(
        folder(),
        "public",
        "data"
      )
      
      if (!dir.exists(data_dir)) {
        dir.create(
          data_dir,
          recursive = TRUE
        )
      }
      
      csv_path <- file.path(
        data_dir,
        paste0(
          dataset_name,
          ".csv"
        )
      )
      
      data_json_path <- file.path(
        data_dir,
        "data.json"
      )
      
      config_path <- file.path(
        folder(),
        "src",
        "config",
        "config.js"
      )
      
      if (!file.exists(config_path)) {
        showNotification(
          "config.js was not found.",
          type = "error"
        )
        
        return()
      }
      
      #
      # Preserve existing files so the import can be
      # completely rolled back if any write fails.
      #
      original_config <- readLines(
        config_path,
        warn = FALSE,
        encoding = "UTF-8"
      )
      
      data_json_existed <- file.exists(
        data_json_path
      )
      
      original_data_json <- if (
        data_json_existed
      ) {
        readLines(
          data_json_path,
          warn = FALSE,
          encoding = "UTF-8"
        )
      } else {
        character()
      }
      
      csv_existed <- file.exists(
        csv_path
      )
      
      original_csv <- if (
        csv_existed
      ) {
        
        connection <- file(
          csv_path,
          open = "rb"
        )
        
        on.exit(
          close(connection),
          add = TRUE
        )
        
        csv_bytes <- readBin(
          connection,
          what = "raw",
          n = file.info(csv_path)$size
        )
        
        close(connection)
        
        on.exit(
          NULL,
          add = FALSE
        )
        
        csv_bytes
        
      } else {
        raw()
      }
      
      #
      # Read existing custom names from config.
      #
      config <- config_file()
      
      existing_custom <- if (
        !is.null(config$custom)
      ) {
        as.character(
          unlist(
            config$custom,
            use.names = FALSE
          )
        )
      } else {
        character()
      }
      
      existing_custom <- trimws(
        existing_custom
      )
      
      existing_custom <- existing_custom[
        nzchar(existing_custom)
      ]
      
      updated_custom <- unique(
        c(
          existing_custom,
          dataset_name
        )
      )
      
      #
      # Build updated config.js.
      #
      config_text <- paste(
        original_config,
        collapse = "\n"
      )
      
      updated_config <- replace_custom_in_config(
        config_text = config_text,
        custom_tables = updated_custom
      )
      
      #
      # Read the existing combined metadata file.
      #
      all_data <- if (
        data_json_existed &&
        file.info(data_json_path)$size > 0
      ) {
        
        tryCatch(
          {
            jsonlite::read_json(
              data_json_path,
              simplifyVector = FALSE
            )
          },
          error = function(error) {
            
            showNotification(
              paste(
                "The existing data.json could not be read:",
                conditionMessage(error)
              ),
              type = "error",
              duration = NULL
            )
            
            NULL
          }
        )
        
      } else {
        
        list()
      }
      
      if (is.null(all_data)) {
        return()
      }
      
      #
      # Add the new custom dataset as another top-level
      # object alongside Data Portal matrices.
      #
      all_data[[
        dataset_name
      ]] <- metadata
      
      tryCatch(
        {
          
          #
          # Write imported CSV.
          #
          csv_output <- import_data$data
          
          geography_columns <- names(
            import_data$variable_types[
              import_data$variable_types == "geography"
            ]
          )
          
          if (length(geography_columns) > 0) {
            
            geography_lookup <- read_custom_geography_lookup()
            
            for (column_name in geography_columns) {
              
              geography_type <- import_data$geography_types[[
                column_name
              ]]
              
              relevant_lookup <- geography_lookup[
                geography_lookup$geography_type %in%
                  c(
                    geography_type,
                    "NI"
                  ),
                ,
                drop = FALSE
              ]
              
              geography_names <- stats::setNames(
                relevant_lookup$geography_name,
                relevant_lookup$geography_code
              )
              
              current_codes <- trimws(
                as.character(
                  csv_output[[
                    column_name
                  ]]
                )
              )
              
              matched_names <- unname(
                geography_names[
                  current_codes
                ]
              )
              
              #
              # Geography codes have already been validated earlier,
              # so every non-missing code should have a matching name.
              #
              keep_missing <- is.na(
                csv_output[[
                  column_name
                ]]
              )
              
              csv_output[[
                column_name
              ]] <- matched_names
              
              csv_output[[
                column_name
              ]][keep_missing] <- NA_character_
            }
          }
          
          utils::write.csv(
            csv_output,
            csv_path,
            row.names = FALSE,
            na = ""
          )
          
          #
          # Update config$custom.
          #
          writeLines(
            updated_config,
            config_path,
            useBytes = TRUE
          )
          
          #
          # Update combined data.json.
          #
          jsonlite::write_json(
            all_data,
            data_json_path,
            pretty = TRUE,
            auto_unbox = TRUE
          )
          
          #
          # Refresh BuildR state.
          #
          config_version(
            config_version() + 1
          )
          
          loaded_tables_version(
            loaded_tables_version() + 1
          )
          
          pending_custom_import(
            NULL
          )
          
          custom_category_orders(
            list()
          )
          
          removeModal()
          
          showNotification(
            paste(
              dataset_name,
              "was imported successfully."
            ),
            type = "message"
          )
        },
        
        error = function(error) {
          
          #
          # Restore config.js.
          #
          writeLines(
            original_config,
            config_path,
            useBytes = TRUE
          )
          
          #
          # Restore or remove data.json.
          #
          if (data_json_existed) {
            
            writeLines(
              original_data_json,
              data_json_path,
              useBytes = TRUE
            )
            
          } else if (file.exists(data_json_path)) {
            
            unlink(
              data_json_path
            )
          }
          
          #
          # Restore or remove imported CSV.
          #
          if (csv_existed) {
            
            connection <- file(
              csv_path,
              open = "wb"
            )
            
            writeBin(
              original_csv,
              connection
            )
            
            close(connection)
            
          } else if (file.exists(csv_path)) {
            
            unlink(
              csv_path
            )
          }
          
          showNotification(
            paste(
              "The CSV import was rolled back after an error:",
              conditionMessage(error)
            ),
            type = "error",
            duration = NULL
          )
        }
      )
    },
    ignoreInit = TRUE
  )
  
}