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
#' @seealso [quantize_palette()] for structure-driven reduction with uniform
#'   hue spacing; [sort_by_similarity()] for ordering by perceptual similarity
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
  unname(vapply(
    split(hex, groups),
    function(x) mean_color(x, space = "oklch"),
    character(1L)
  ))
}


#' Quantize a color palette to evenly-spaced hue bins
#'
#' Assigns each color to the nearest bin on a regular hue grid in Oklab
#' space, then returns one averaged representative per occupied bin.
#' Unlike [reduce_palette()], which is data-driven and may produce
#' irregularly spaced output, this function guarantees that surviving colors
#' are separated by multiples of (\eqn{360^\circ / \texttt{n\_hues}}) in hues.
#'
#' @param hex `Character` vector of hex color values (e.g., `"#FF5733"`).
#'   Must not contain `NA` values. Duplicates are removed (keeping the
#'   first occurrence) before quantization.
#' @param n_hues Number of equal-width bins to divide the 360° hue circle
#'   into. Each bin spans \eqn{360^\circ / \texttt{n\_hues}} degrees.
#'   A value of 1 returns a single averaged color.
#'   Default: 12 (one bin per 30°).
#'
#' @return A `character` vector of hex colors, one per occupied hue bin,
#'   ordered by hue (ascending). The length is at most `n_hues`;
#'   fewer are returned if some bins contain no input colors.
#'
#' @details
#' Each input color is assigned to the hue bin whose center is closest to
#' its Oklab hue angle. All colors within a bin are averaged using
#' [mean_color()], so the output lightness and chroma are determined by
#' the input data — this function regularizes only the hue axis.
#'
#' Colors with very low chroma (near-gray) have a poorly defined hue angle
#' in Oklab. They are still assigned to a bin, but this has minimal effect
#' on the output since the averaged representative will also have low
#' chroma.
#'
#' @examples
#' pal <- c(
#'   "#FF5733", "#33FF57", "#3357FF", "#FF3357", "#3357FF",
#'   "#FF33FF", "#FFFF33", "#33FFFF"
#' )
#' quantize_palette(pal, n_hues = 6)
#' quantize_palette(pal, n_hues = 4)
#'
#' @seealso [reduce_palette()] for data-driven reduction without imposing
#'   a regular hue structure; [sort_by_similarity()] for ordering by
#'   perceptual similarity without reducing; [sort_by_attribute()] for
#'   ordering by a single perceptual attribute.
#'
#' @export
quantize_palette <- function(hex,
                             n_hues = 12) {
  hex <- .validate_hex(hex, normalize = TRUE)

  if (!is.numeric(n_hues) || length(n_hues) != 1 || is.na(n_hues) ||
    !is.finite(n_hues) || n_hues < 1) {
    stop("`n_hues` must be a single finite number >= 1.")
  }
  if (n_hues != floor(n_hues)) stop("`n_hues` must be a whole number.")

  hex <- hex[!duplicated(hex)]

  rgb <- t(grDevices::col2rgb(hex, alpha = FALSE)) / 255
  lch <- .oklab_to_oklch(.srgb_to_oklab(rgb))

  # Equal-width hue bins: 0°, 30°, 60°, ... (for n_hues = 12)
  grid_hues <- seq(0, 360, length.out = n_hues + 1)[1:n_hues]

  # Assign each color to the nearest bin
  hue_bin <- findInterval(lch[, "H"], c(grid_hues, 360))

  # Average all colors in each occupied bin
  occupied <- sort(unique(hue_bin))
  vapply(occupied, function(b) {
    idx <- which(hue_bin == b)
    mean_color(hex[idx])
  }, character(1L))
}
