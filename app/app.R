#' Shiny Annotation App for Manual Content Coding
#'
#' Provides an interface for coders to annotate videos with:
#' - Creator type, content type, attitude toward RRM
#' - Visual elements, mDISCERN quality score
#' - Free-text notes
#'
#' Supports multiple coders and tracks progress.

library(shiny)
library(DT)

# Source project code
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

ui <- shiny::fluidPage(
  shiny::titlePanel("RRM Content Coding App"),

  shiny::sidebarLayout(
    shiny::sidebarPanel(
      width = 3,
      shiny::textInput("coder_id", "Coder ID:", value = "coder_1"),
      shiny::selectInput("platform_filter", "Platform:",
                         choices = c("All", "tiktok", "instagram")),
      shiny::actionButton("load_data", "Load Videos", class = "btn-primary"),
      shiny::hr(),
      shiny::htmlOutput("progress_text"),
      shiny::hr(),
      shiny::actionButton("save_coding", "Save Progress", class = "btn-success"),
      shiny::downloadButton("download_coding", "Download CSV")
    ),

    shiny::mainPanel(
      width = 9,
      shiny::tabsetPanel(
        shiny::tabPanel(
          "Code Videos",
          shiny::fluidRow(
            shiny::column(6,
              shiny::h4("Video Info"),
              shiny::verbatimTextOutput("video_info")
            ),
            shiny::column(6,
              shiny::h4("Coding Form"),
              shiny::selectInput("creator_type", "Creator Type:",
                                 choices = c("", CREATOR_TYPES)),
              shiny::selectInput("content_type", "Content Type:",
                                 choices = c("", CONTENT_TYPES)),
              shiny::selectInput("attitude", "Attitude Toward RRM:",
                                 choices = c("", ATTITUDES)),
              shiny::checkboxGroupInput("visual_elements", "Visual Elements:",
                                        choices = VISUAL_ELEMENTS),
              shiny::sliderInput("mdiscern", "mDISCERN Score:", 1, 5, 3, step = 1),
              shiny::textAreaInput("notes", "Notes:", rows = 3),
              shiny::actionButton("submit_code", "Submit & Next",
                                  class = "btn-primary"),
              shiny::actionButton("prev_video", "Previous"),
              shiny::actionButton("next_video", "Next")
            )
          )
        ),

        shiny::tabPanel(
          "Progress Overview",
          DT::dataTableOutput("coding_table")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # Reactive values
  rv <- shiny::reactiveValues(
    videos = NULL,
    coding = NULL,
    current_idx = 1
  )

  # Load videos
  shiny::observeEvent(input$load_data, {
    # Try to load processed videos
    tiktok_path <- data_path("processed", "tiktok_videos.csv")
    insta_path <- data_path("processed", "instagram_posts.csv")

    dfs <- list()
    if (file.exists(tiktok_path)) {
      dfs <- c(dfs, list(readr::read_csv(tiktok_path, show_col_types = FALSE)))
    }
    if (file.exists(insta_path)) {
      dfs <- c(dfs, list(readr::read_csv(insta_path, show_col_types = FALSE)))
    }

    if (length(dfs) == 0) {
      shiny::showNotification("No video data found. Run collection first.",
                              type = "error")
      return()
    }

    rv$videos <- dplyr::bind_rows(dfs)

    if (input$platform_filter != "All") {
      rv$videos <- dplyr::filter(rv$videos, platform == input$platform_filter)
    }

    # Load or create coding template
    coding_path <- data_path("coded", paste0(input$coder_id, "_coding.csv"))
    if (file.exists(coding_path)) {
      rv$coding <- readr::read_csv(coding_path, show_col_types = FALSE)
      shiny::showNotification("Loaded existing coding progress.", type = "message")
    } else {
      rv$coding <- create_coding_template(rv$videos$id, input$coder_id)
    }

    rv$current_idx <- 1
    shiny::showNotification(
      glue::glue("Loaded {nrow(rv$videos)} videos."), type = "message"
    )
  })

  # Display current video info
  output$video_info <- shiny::renderText({
    shiny::req(rv$videos)
    v <- rv$videos[rv$current_idx, ]
    paste(
      glue::glue("Video {rv$current_idx} of {nrow(rv$videos)}"),
      glue::glue("ID: {v$id}"),
      glue::glue("Platform: {v$platform}"),
      glue::glue("Username: {v$username}"),
      glue::glue("Posted: {v$create_time}"),
      glue::glue("Likes: {v$like_count} | Comments: {v$comment_count}"),
      glue::glue("Description: {substr(v$description, 1, 500)}"),
      sep = "\n"
    )
  })

  # Progress display
  output$progress_text <- shiny::renderUI({
    shiny::req(rv$coding)
    coded <- sum(!is.na(rv$coding$creator_type))
    total <- nrow(rv$coding)
    pct <- round(coded / total * 100, 1)
    shiny::HTML(glue::glue(
      "<b>Progress:</b> {coded}/{total} ({pct}%)"
    ))
  })

  # Navigation
  shiny::observeEvent(input$next_video, {
    shiny::req(rv$videos)
    rv$current_idx <- min(rv$current_idx + 1, nrow(rv$videos))
  })

  shiny::observeEvent(input$prev_video, {
    rv$current_idx <- max(rv$current_idx - 1, 1)
  })

  # Submit coding
  shiny::observeEvent(input$submit_code, {
    shiny::req(rv$coding, rv$videos)

    idx <- rv$current_idx
    rv$coding$creator_type[idx] <- input$creator_type
    rv$coding$content_type[idx] <- input$content_type
    rv$coding$attitude[idx] <- input$attitude
    rv$coding$visual_elements[idx] <- paste(input$visual_elements, collapse = ", ")
    rv$coding$mdiscern_score[idx] <- input$mdiscern
    rv$coding$notes[idx] <- input$notes
    rv$coding$coded_at[idx] <- as.character(Sys.time())

    # Auto-advance
    rv$current_idx <- min(rv$current_idx + 1, nrow(rv$videos))

    shiny::showNotification("Coding saved!", type = "message", duration = 1)
  })

  # Save to file
  shiny::observeEvent(input$save_coding, {
    shiny::req(rv$coding)
    path <- data_path("coded", paste0(input$coder_id, "_coding.csv"))
    readr::write_csv(rv$coding, path)
    shiny::showNotification(glue::glue("Saved to {path}"), type = "message")
  })

  # Download
  output$download_coding <- shiny::downloadHandler(
    filename = function() paste0(input$coder_id, "_coding.csv"),
    content = function(file) readr::write_csv(rv$coding, file)
  )

  # Progress table
  output$coding_table <- DT::renderDataTable({
    shiny::req(rv$coding)
    rv$coding |>
      dplyr::select(video_id, creator_type, content_type, attitude,
                     mdiscern_score, coded_at)
  })
}

shiny::shinyApp(ui, server)
