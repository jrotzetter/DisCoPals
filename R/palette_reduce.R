#' Group similar colors and reduce to representative colors
#'
#' Hierarchically clusters colors in \eqn{\Delta E_{OK2}} space (Ward D2)
#' and returns the OKLCH mean of each cluster.
#'
#' @param hex `Character` vector of hex colors. Duplicates are removed
#'   (case-insensitive) before clustering.
#' @param threshold Cut height for the Ward D2 dendrogram, on the
#'   merge-height scale (not directly on the \eqn{\Delta E_{OK2}} scale).
#'   For two singleton colors the merge height equals
#'   \eqn{\Delta E_{OK2} / \sqrt{2}}, so a threshold *t* merges pairs with
#'   \eqn{\Delta E_{OK2} \le t \cdot \sqrt{2}}. A value of 0 returns each
#'   unique color unchanged, while a value ≥ the maximum pairwise merge
#'   height returns a single color. Default: 0.15.
#' @param n Optional target number of output colors (overrides `threshold`).
#'   Capped at the number of unique colors in `hex`. When both `n` and
#'   `threshold` are non-`NULL`, `n` takes precedence and `threshold` is ignored.
#'
#' @return `Character` vector of hex colors, one per cluster. The returned
#'   colors are ordered by the left-to-right cluster order in the dendrogram
#'   (i.e., leaf order), not by their position in `hex`.
#'
#' @details
#' Colors are converted to Oklab (\eqn{\Delta E_{OK2}} space), then
#' hierarchically clustered with Ward D2, and each cluster is reduced to
#' its representative via [mean_color()].
#'
#' Because \eqn{\Delta E_{OK2}} weights chromatic (a/b) differences twice as
#' heavily as lightness (L) differences, the same threshold is more
#' restrictive for hue/chroma variation than for lightness variation.
#'
#' Practical guidance:
#' \itemize{
#'   \item `0.10`: conservative; only merges near-duplicates
#'   \item `0.15`: (default) merges same-hue, same-lightness shades
#'   \item `0.20`: merges same-hue-family colors
#'   \item `0.30`: permissive; may merge adjacent hues
#' }
#'
#' \eqn{\Delta E_{OK2}} is the weighted Euclidean distance in Oklab
#' (W3C, CSS Color Module Level 4, §20.4), with a and b scaled by 2
#' relative to \eqn{\Delta E_{OK}}. Because Oklab L ranges 0--1 rather
#' than 0--100 as in CIELAB, \eqn{\Delta E_{OK2}} values are typically
#' one to two orders of magnitude smaller than \eqn{\Delta E_{2000}}
#' values, so the `threshold` values above are on a correspondingly
#' compressed scale.
#'
#' Note that [mean_color()] computes a **polar** (OKLCH) mean, which
#' preserves chroma; this differs slightly from the Cartesian centroid
#' that Ward D2 would strictly optimize. For tight clusters (small
#' `threshold`) the two are nearly identical.
#'
#' @examples
#' pal <- c("#FF5733", "#FF6644", "#33FF57", "#33CC55", "#3357FF")
#' reduce_palette(pal) # data-driven
#' reduce_palette(pal, n = 3) # target count
#'
#' @seealso [sort_by_similarity()] for ordering by perceptual similarity
#'   without reducing; [sort_by_attribute()] for ordering by a single
#'   perceptual attribute.
#'
#' @export
reduce_palette <- function(hex, threshold = 0.15, n = NULL) {
  hex <- .validate_hex(hex, normalize = TRUE)

  if (!is.numeric(threshold) || length(threshold) != 1 ||
    is.na(threshold) || threshold < 0 || is.infinite(threshold)) {
    stop("`threshold` must be a single finite non-negative number.")
  }

  if (!is.null(n) && (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1)) {
    stop("`n` must be a single number >= 1.")
  }
  if (!is.null(n) && n != floor(n)) stop("`n` must be a whole number.")

  hex <- hex[!duplicated(hex)]

  if (length(hex) < 2) {
    return(hex)
  }
  if (!is.null(n)) n <- min(n, length(hex))

  # Convert to Oklab
  rgb <- t(grDevices::col2rgb(hex, alpha = FALSE)) / 255
  oklab <- .srgb_to_oklab(rgb)

  # Pairwise Euclidean distance = ΔE_OK2
  oklab[, 2:3] <- 2 * oklab[, 2:3] # scale a, b by 2
  d <- stats::dist(oklab, method = "euclidean")

  # Hierarchical clustering
  hc <- stats::hclust(d, method = "ward.D2")

  # Cut the tree
  if (!is.null(n)) {
    groups <- stats::cutree(hc, k = n)
  } else {
    groups <- stats::cutree(hc, h = threshold)
  }

  # Average each cluster
  unname(vapply(split(hex, groups),
                function(x) mean_color(x, space = "oklch"),
                character(1L)))
}
