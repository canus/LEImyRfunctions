#' Theme ggplot2: Sociale Wetenschappen (FSW)
#'
#' #' Sociale Wetenschappen plot theme for \pkg{ggplot2} with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param fsw main colour faculty
#' @param fsw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Sociale Wetenschappen theme LEI.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_fsw()


theme_fsw <- function(txt = "#000000", lei = "#001158", lei_st = "#524f47", fsw = "#6433AB", fsw_sub = "#CCBBFF") {
  theme_grey() +
    theme(
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = fsw),
      plot.subtitle = element_text(colour = lei),
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label previously would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Sociale Wetenschappen (FSW)
#'
#' Sociale Wetenschappen theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param fsw main colour faculty
#' @param fsw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Sociale Wetenschappen theme LEI.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_void
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_fsw_no_axis()


theme_fsw_no_axis <- function(txt = "#000000", lei = "#001158", lei_st = "#524f47", fsw = "#6433AB", fsw_sub = "#CCBBFF") {
  theme_void() +
    theme(
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = fsw),
      plot.subtitle = element_text(colour = lei),
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label previously would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: LEI Sociale Wetenschappen
#'
#' LEI Sociale Wetenschappen theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param fsw main colour faculty
#' @param fsw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the LEI Sociale Wetenschappen theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_minimal
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_fsw_heatmap()

theme_fsw_heatmap <- function(txt = "#000000", lei = "#001158", lei_st = "#524f47", fsw = "#6433AB", fsw_sub = "#CCBBFF") {
  theme_minimal() +
    theme(
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = fsw),
      plot.subtitle = element_text(colour = lei),
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label previously would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}

