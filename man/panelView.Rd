\name{panelview}
\alias{panelview}
\title{Panel data visualization}
\description{Visualizes missing values, treatment and outcome variables, and their relationships in panel data}
\usage{panelview(data, formula = NULL, Y = NULL, D = NULL,
            X = NULL, index,
            ignore.treat = FALSE, type = "treat",
            outcome.type = "continuous",
            treat.type = NULL, by.group = FALSE, by.group.side = FALSE, 
            by.timing = FALSE, theme.bw = TRUE,
            theme = "default", group.mean.overlay = FALSE,
            xlim = NULL, ylim = NULL,
            xlab = NULL, ylab = NULL,
            gridOff = FALSE, legendOff = FALSE,
            legend.labs = NULL, main = NULL,
            pre.post = NULL, id = NULL, show.id = NULL,
            color = NULL, axis.adjust = FALSE, axis.lab = "both",
            axis.lab.gap = c(0, 0), axis.lab.angle = NULL, shade.post = FALSE,
            cex.main = 15, cex.main.sub = 12, cex.axis = 8,
            cex.axis.x = NULL, cex.axis.y = NULL,
            cex.lab = 12, cex.legend = 12, background = NULL,
            style = NULL, by.unit = FALSE, lwd = 0.2, leave.gap = FALSE,
            display.all = NULL, by.cohort = FALSE,
            collapse.history = NULL, report.missing = FALSE,
            show.singletons = TRUE,
            sample = NULL, sample.sort = FALSE,
            highlight.components = TRUE,
            layout = "fr", node.size = 3,
            show.labels = "auto", edge.color = "gray70",
            edge.alpha = NULL, edge.width = NULL,
            singleton.color = "#D7263D")
}
\arguments{
  \item{data}{a data frame (the panel does not have to be balanced) \emph{or} a fitted panel-estimator object of class \code{"fect"}, \code{"gsynth"}, \code{"tjbal"}, or \code{"cip"}. When a fitted object is supplied, panelview reconstructs \code{data}, \code{formula}, and \code{index} from the object's slots (\code{$Y.dat}, \code{$D.dat}, \code{$id}, \code{$rawtime}, \code{$index}, \code{$Y}, \code{$D}) and auto-pulls \code{$sample}. This removes the data-consistency burden: the rendered panel is, by construction, the one the estimator saw.}
  \item{formula}{an object of class "formula": a symbolic description of the model to be fitted. The first variable on the right-hand-side is designated as the treatment indicator if \code{ignore.treat = FALSE}. If there is not any covariates, the formula should be like \code{Y~1}, where \code{Y} is the outcome variable.}
  \item{Y}{variable name of the outcome. Ignored if \code{formula} is provided.}
  \item{D}{variable name of the treatment. Ignored if \code{formula} is provided.}
  \item{X}{variable name of the time-varying covariates. Ignored if \code{formula} is provided.}
  \item{index}{a two-element string vector specifying the unit (group) and time indicators. Must be of length 2.}
  \item{ignore.treat}{a logical flag indicating whether there is a treatment variable. Default value is \code{ignore.treat = FALSE}.}
  \item{type}{a string that specifies the type of the plot. Must be one of \code{"treat"} (default), which plots the treatment status of each unit at each time point, \code{"missing"}, which plots the missing-data, \code{"outcome"}, which plots the raw outcome data, \code{"bivariate"}, which plots time series of outcome and treatment in one graph, or \code{"network"}, which plots a k-partite graph of the panel structure showing connected components, singletons, and weighted edges. Aliases: \code{"graph"} and \code{"singleton"} both map to \code{"network"}.}
  \item{outcome.type}{a string that specifies the type of outcome variable. Must be either \code{"continuous"}(default) or \code{"discrete"}. For a continuous variable, time series lines for specified units will be plotted, and for discrete response, jitter-ed points at each time period will be plotted.}
  \item{treat.type}{a string that specifies the type of treatment variable. Must be either \code{"continuous"} or \code{"discrete"}. The default is NULL, which means the option will be decided based on the number of unique treatment values: if the number is bigger than 5, it will be set as "continuous"; otherwise, it will be set as "discrete". \code{"discrete"} is only honored with fewer than 5 unique values; with 5 or more, the treatment is plotted as "continuous".}
  \item{by.group}{a logic flag indicating whether the data should be plotted in a column in separate groups based on treatment status changes for the outcome plot. }
  \item{by.group.side}{a logical flag indicating whether to arrange subfigures of \code{by.group = TRUE} in a row rather than in a column.}
  \item{by.timing}{a logic flag indicating whether the units should be sorted based on the timing of receiving the treatment for the treat plot.}
  \item{theme.bw}{a logical flag specifying whether to use a black-and-white theme.}
  \item{theme}{a string specifying an optional named theme; one of \code{"default"} (the original panelView palette and onset-line style) or \code{"red"} (a high-contrast publication-paper recipe: gray control / brick-red treated-post for the binary status palette and outcome lines, with a solid-black dashed treatment-onset marker). Default \code{"default"}.}
  \item{group.mean.overlay}{a logical flag for the outcome plot. When \code{TRUE}, per-unit trajectories are dimmed and a heavy group-mean line plus a 10--90\% quantile ribbon are overlaid per treatment-status group. Currently implemented for the main DID continuous-outcome path (\code{type = "outcome"}, \code{outcome.type = "continuous"}, \code{by.group = FALSE}); other variants ignore the argument. Default \code{FALSE}.}
  \item{xlim}{a two-element numeric vector specifying the range of x-axis. When the class of time variable is string, must specify the range of strings to be shown, e.g. \code{xlim=c(1,30)}.}
  \item{ylim}{a two-element numeric vector specifying the range of y-axis.}
  \item{xlab}{a string indicating the label of the x-axis.}
  \item{ylab}{a string indicating the label of the y-axis.}
  \item{gridOff}{a logical flag controlling whether to show the grid lines on the treat plot..}
  \item{legendOff}{a logical flag controlling whether to show the legend.}
  \item{legend.labs}{a vector specifying the legend labels. Ignored when \code{legendOff=TRUE}.}
  \item{main}{a string that controls the title of the plot.}
  \item{pre.post}{a logical flag indicating whether to distinguish control status of treated units from that of control units. Only used for staggered data in the treat and outcome plots.}
  \item{id}{a vector specifying units to be shown in the plot. Useful when the number of units is very large.}
  \item{show.id}{a numeric vector or sequence specifying the sorted order of units to be shown in the \code{"treat"} plot. Useful when the number of units is very large. Ignored if \code{!is.null("id")}.}
  \item{color}{a character vector specifying colors for the plot. An unnamed vector is treated positionally (matching the active break order). A named vector accepts any subset of: \code{"control"} (Under Control), \code{"treated"} (Under Treatment), \code{"treated.pre"} (Treated Pre, three-state binary only), \code{"missing"} (Missing observations), \code{"unused.control"} (Not used: Under Control), \code{"unused.treated"} (Not used: Under Treatment). Unspecified names keep their theme default. Default \code{NULL}.}
  \item{axis.adjust}{a logic flag indicating whether to adjust labels on the x-axis.  Useful when the class of time variable is string and there are many time periods.}
  \item{axis.lab}{a string indicating whether labels on the x- and y-axis will be shown. There are four options: \code{"both"} (default): labels on both axes will be shown; \code{"unit"}: only labels on y-axis will be shown; \code{"time"}: only labels on the x-axis will be shown; \code{"off"}: no labels will be shown.}
  \item{axis.lab.gap}{a numeric vector setting the gaps between labels on the x- or y-axis for the plot. Default is \code{axis.lab.gap = c(0, 0)}, which means that all labels will be shown. Useful for datasets with large N or T.}
  \item{axis.lab.angle}{a numeric value setting the angle (degrees) of the labels shown on the x-axis. Must be between 0 and 90.}
  \item{shade.post}{a logical flag controlling whether to shade the post-treatment periods. Ignored if \code{type = "treat"} or no treatment variable is supplied.}
  \item{cex.main}{a numeric value (pt) specifying the fontsize of the main title.}
  \item{cex.main.sub}{a numeric value (pt) specifying the fontsize of the subtitles. Ignored if \code{type = "treat"} or \code{by.group = FALSE.}}
  \item{cex.axis}{a numeric value (pt) specifying the fontsize of the texts on the axes; overwritten by \code{cex.axis.x} or \code{cex.axis.y}.}
  \item{cex.axis.x}{a numeric value (pt) specifying the fontsize of the texts on the x-axis.}
  \item{cex.axis.y}{a numeric value (pt) specifying the fontsize of the texts on the y-axis.}
  \item{cex.lab}{a numeric value (pt) specifying the fontsize of the axis titles.}
  \item{cex.legend}{a numeric value (pt) specifying the fontsize of the legend.}
  \item{background}{a character specifying the background color.}
  \item{by.unit}{a logic flag indicating whether to plot by each specified units or to plot mean D and Y against time in the same graph.}
  \item{style}{a string vector to set line/connected line/bar styles for the outcome and treatment variables.}
  \item{lwd}{a numeric value (pt) specifying the line width when plotting time series of treatment and outcome variables.}
  \item{leave.gap}{a logical flag indicating whether to keep time gaps as  white bars if time is not evenly distributed (possibly due to missing data). Default value is \code{leave.gap = FALSE}.}
  \item{display.all}{a logical flag indicating whether to show all units if the number of units is more than 500, otherwise we randomly select 500 units to present. By default, a "bivariate" plot with \code{by.unit = FALSE} averages over all units; set \code{display.all = FALSE} to average over 500 randomly selected units.}
  \item{by.cohort}{a logical flag indicating whether to plot the average outcome lines based on unique treatment histories in an "outcome" plot.}
  \item{collapse.history}{a logical flag indicating whether to collapse units by treat history in a "treat"" plot.}
  \item{report.missing}{a logical flag indicating whether to report missingness in the included variables.}
  \item{show.singletons}{logical. If \code{TRUE} (default), singleton nodes (degree-1) are highlighted with a red outline ring. Only used when \code{type = "network"}.}
  \item{sample}{an estimation-sample indicator. Accepts a logical \eqn{T \times N} matrix marking cells used by the estimator (\code{TRUE} = used, \code{FALSE} = not used), or a fitted object of class \code{"fect"}, \code{"gsynth"}, \code{"tjbal"}, or \code{"cip"} whose \code{$sample} slot is pulled automatically. When supplied, cells with \code{sample = FALSE} render in a faded \dQuote{Not used} variant of the palette; cells with \code{sample = TRUE} use the normal colors. The matrix is aligned to the panel by row/column names if present (extra cells in the data are padded with \code{FALSE}; extras in the sample raise an error). Default \code{NULL}.}
  \item{sample.sort}{a logical flag. When \code{TRUE} (and a \code{sample} is supplied), units that appear in the estimation sample (\code{colSums(sample) > 0}) are sorted above units that do not. Combines with \code{by.timing} as primary/secondary sort keys: \code{sample.sort = TRUE} (primary) + \code{by.timing = TRUE} (secondary by treatment timing). Default \code{FALSE}.}
  \item{highlight.components}{logical. If \code{TRUE} (default), connected components are shaded with convex hulls. Only used when \code{type = "network"}.}
  \item{layout}{character. Layout algorithm for the bipartite graph. One of \code{"fr"} (Fruchterman-Reingold, default), \code{"bipartite"}, or \code{"circle"}. Only used when \code{type = "network"}.}
  \item{node.size}{numeric. Size of nodes in the graph. Default is 3. Only used when \code{type = "network"}.}
  \item{show.labels}{character. When to show node labels. One of \code{"auto"} (default, show if N+T <= 50), \code{"all"}, \code{"singletons"}, or \code{"none"}. Only used when \code{type = "network"}.}
  \item{edge.color}{character. Color of edges. Default is \code{"gray70"} (auto-adjusted by density). Only used when \code{type = "network"}.}
  \item{edge.alpha}{numeric (0--1) or \code{NULL}. Edge transparency. \code{NULL} (default) auto-scales based on edge count. Only used when \code{type = "network"}.}
  \item{edge.width}{numeric or \code{NULL}. Edge line width in mm. \code{NULL} (default) auto-scales based on edge count. Only used when \code{type = "network"}.}
  \item{singleton.color}{character. Color used to highlight singleton nodes (degree-1). Default is \code{"#D7263D"} (crimson). Only used when \code{type = "network"} and \code{show.singletons = TRUE}.}
}

\details{
  panelview visualizes the treatment status, missing values, and raw outcome data of a time-series cross-sectional dataset.
}

\author{
  Hongyu Mou <hongyumou@g.ucla.edu>

  Licheng Liu <liulch@mit.edu>

  Yiqing Xu <yiqingxu@stanford.edu>
}


\examples{
library(panelView)
data(panelView)
panelview(turnout ~ policy_edr + policy_mail_in + policy_motor,
          data = turnout, index = c("abb","year"))
}
\references{
Hongyu Mou, Licheng Liu and Yiqing Xu (2023). "Panel Data Visualization in {R} ({panelView}) and {Stata} ({panelview})." Journal of Statistical Software, 107(7), pp. 1--20. <doi:10.18637/jss.v107.i07>
}




