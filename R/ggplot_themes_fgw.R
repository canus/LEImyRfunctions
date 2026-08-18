#' Theme ggplot2: Geesteswetenschappen (FGW)
#'
#' Geesteswetenschappen plot theme for \pkg{ggplot2} with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param fgw main colour faculty
#' @param fgw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Geesteswetenschappen theme LEI.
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
#'  theme_fgw()


theme_fgw <- function(txt = "#000000", lei = "#001158", lei_st = "#524f47", fgw = "#4D781F", fgw_sub ="#E2F6CB")  {
  theme_grey() +
    theme(
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = fgw),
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





#' Theme ggplot2: LEI Geesteswetenschappen
#'
#' LEI Geesteswetenschappen theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param fgw main colour faculty
#' @param fgw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the LEI Geesteswetenschappen theme.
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
#'  theme_fgw_heatmap()

theme_fgw_heatmap <- function(txt = "#000000", lei = "#001158", lei_st = "#524f47", fgw = "#4D781F", fgw_sub ="#E2F6CB")  {
  theme_minimal() +
    theme(
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = fgw),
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


