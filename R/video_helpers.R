#' Internal Helper: Generate Typing States
#'
#' Pre-computes all text states for each frame of the video.
#'
#' @param lines A character vector of script lines.
#' @param delay The delay (in seconds) between typing each character.
#' @param fps Frames per second for the video.
#' @return A list of typing states, each containing visible_lines and cursor_pos.
#' @keywords internal
.generate_typing_states <- function(lines, delay, fps) {

  total_chars <- sum(nchar(lines)) + length(lines)
  frames_per_char <- max(1, round(delay * fps))
  total_frames <- total_chars * frames_per_char

  states <- vector("list", total_frames)
  char_index <- 0


  for (frame in seq_len(total_frames)) {
    chars_to_show <- floor((frame - 1) / frames_per_char)
    state <- .get_state_at_char(lines, chars_to_show)
    states[[frame]] <- state
  }

  states
}

#' Internal Helper: Get State at Character Index
#'
#' Determines what text should be visible at a given character count.
#'
#' @param lines A character vector of script lines.
#' @param char_count Number of characters typed so far.
#' @return A list with visible_lines (character vector) and cursor_pos (list with line and col).
#' @keywords internal
.get_state_at_char <- function(lines, char_count) {
  visible_lines <- character(0)
  remaining <- char_count
  cursor_line <- 1
  cursor_col <- 0


  for (i in seq_along(lines)) {
    line <- lines[i]
    line_len <- nchar(line)

    if (remaining <= 0) {
      cursor_line <- i
      cursor_col <- 0
      break
    } else if (remaining <= line_len) {
      visible_lines <- c(visible_lines, substr(line, 1, remaining))
      cursor_line <- i
      cursor_col <- remaining
      remaining <- 0
      break
    } else {
      visible_lines <- c(visible_lines, line)
      remaining <- remaining - line_len - 1
      cursor_line <- i + 1
      cursor_col <- 0
    }
  }

  if (length(visible_lines) == 0) {
    visible_lines <- ""
  }

  list(
    visible_lines = visible_lines,
    cursor_pos = list(line = cursor_line, col = cursor_col)
  )
}

#' Internal Helper: Render Frame
#'
#' Renders a single frame of the typing animation to a PNG file.
#'
#' @param state The typing state for this frame.
#' @param frame_num The frame number (used for cursor blink timing).
#' @param output_path Path to save the PNG file.
#' @param width Video width in pixels.
#' @param height Video height in pixels.
#' @param bg_color Background color.
#' @param text_color Text color.
#' @param font_size Font size in points.
#' @param font_family Font family name.
#' @param cursor Whether to show cursor.
#' @param cursor_blink_rate Cursor blink rate in seconds.
#' @param fps Frames per second.
#' @keywords internal
.render_frame <- function(state, frame_num, output_path, width, height,
                          bg_color, text_color, font_size, font_family,
                          cursor, cursor_blink_rate, fps) {

  grDevices::png(output_path, width = width, height = height,
                 units = "px", res = 96, bg = bg_color)

  on.exit(grDevices::dev.off(), add = TRUE)

  graphics::par(mar = c(0, 0, 0, 0), bg = bg_color)
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))

  char_width <- 0.012
  line_height <- 0.045
  margin_left <- 0.03
  margin_top <- 0.95

  visible_lines <- state$visible_lines
  cursor_pos <- state$cursor_pos

  for (i in seq_along(visible_lines)) {
    y_pos <- margin_top - (i - 1) * line_height
    graphics::text(margin_left, y_pos, visible_lines[i],
                   adj = c(0, 1), col = text_color,
                   family = font_family, cex = font_size / 12)
  }

  if (cursor) {
    blink_frames <- round(cursor_blink_rate * fps)
    cursor_visible <- ((frame_num - 1) %% (2 * blink_frames)) < blink_frames

    if (cursor_visible) {
      cursor_y <- margin_top - (cursor_pos$line - 1) * line_height
      cursor_x <- margin_left + cursor_pos$col * char_width
      graphics::text(cursor_x, cursor_y, "\u2588",
                     adj = c(0, 1), col = text_color,
                     family = font_family, cex = font_size / 12)
    }
  }

  invisible(NULL)
}
