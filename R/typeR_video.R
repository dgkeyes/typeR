#' Export Typing Animation to MP4 Video
#'
#' Renders the typing animation of an R script file to an MP4 video file.
#' This creates a video showing text appearing character by character,
#' simulating live coding for presentations or tutorials.
#'
#' @param file Path to the R script file to simulate typing.
#' @param output Path for the output MP4 video file (default: "typing.mp4").
#' @param delay The delay (in seconds) between typing each character (default: 0.05).
#' @param fps Frames per second for the video (default: 30).
#' @param width Video width in pixels (default: 1280).
#' @param height Video height in pixels (default: 720).
#' @param bg_color Background color (default: "#1e1e1e", dark terminal style).
#' @param text_color Text color (default: "#d4d4d4", light gray).
#' @param font_size Font size in points (default: 18).
#' @param font_family Monospace font family (default: "Courier").
#' @param cursor Whether to show a blinking cursor (default: TRUE).
#' @param cursor_blink_rate Cursor blink interval in seconds (default: 0.5).
#'
#' @return Invisibly returns the path to the created video file.
#' @export
#'
#' @examples
#' \dontrun{
#' # Create a simple test script
#' writeLines(c("# Hello World", "x <- 1 + 1", "print(x)"), "test.R")
#'
#' # Generate video with default dark theme
#' typeR_video("test.R", "output.mp4")
#'
#' # Generate video with custom light theme
#' typeR_video("test.R", "light_theme.mp4",
#'             bg_color = "#ffffff",
#'             text_color = "#000000",
#'             font_size = 24)
#'
#' # Generate video without cursor
#' typeR_video("test.R", "no_cursor.mp4", cursor = FALSE)
#' }
typeR_video <- function(file,
                        output = "typing.mp4",
                        delay = 0.05,
                        fps = 30,
                        width = 1280,
                        height = 720,
                        bg_color = "#1e1e1e",
                        text_color = "#d4d4d4",
                        font_size = 18,
                        font_family = "Courier",
                        cursor = TRUE,
                        cursor_blink_rate = 0.5) {

  if (!requireNamespace("av", quietly = TRUE)) {
    stop("Package 'av' is required for video export. Install it with: install.packages('av')")
  }

  if (!file.exists(file)) {
    stop("The file does not exist. Please provide a valid file path.")
  }

  lines <- readLines(file)

  if (length(lines) == 0) {
    stop("The file is empty. Please provide a file with content.")
  }

  message("Generating typing animation frames...")
  states <- .generate_typing_states(lines, delay, fps)

  temp_dir <- tempfile("typeR_frames_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  frame_files <- character(length(states))
  total_frames <- length(states)

  for (i in seq_along(states)) {
    frame_path <- file.path(temp_dir, sprintf("frame_%05d.png", i))
    frame_files[i] <- frame_path

    .render_frame(
      state = states[[i]],
      frame_num = i,
      output_path = frame_path,
      width = width,
      height = height,
      bg_color = bg_color,
      text_color = text_color,
      font_size = font_size,
      font_family = font_family,
      cursor = cursor,
      cursor_blink_rate = cursor_blink_rate,
      fps = fps
    )

    if (i %% 100 == 0 || i == total_frames) {
      message(sprintf("Rendered %d/%d frames (%.0f%%)",
                      i, total_frames, 100 * i / total_frames))
    }
  }

  message("Encoding video...")
  av::av_encode_video(frame_files, output = output, framerate = fps)

  message(sprintf("Video saved to: %s", output))
  invisible(output)
}
