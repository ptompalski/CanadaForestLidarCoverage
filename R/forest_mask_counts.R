forest_mask_counts <- function(mask, polygons) {
  classes <- as.character(1:3)
  counts <- matrix(
    0, nrow = nrow(polygons), ncol = length(classes),
    dimnames = list(NULL, classes)
  )
  if (!nrow(polygons)) {
    return(as.data.frame(counts))
  }

  names(mask) <- "forest_class"
  extracted <- terra::extract(mask, polygons, fun = table, na.rm = TRUE)
  if (is.null(extracted) || !nrow(extracted)) {
    return(as.data.frame(counts))
  }

  if (all(c("forest_class", "count") %in% names(extracted))) {
    # Current terra returns one row per polygon and class.
    class_index <- match(as.character(extracted$forest_class), classes)
    if (anyNA(class_index)) {
      stop("Unexpected value in the forest mask; expected classes 1, 2, and 3.")
    }
    counts[cbind(extracted$ID, class_index)] <- extracted$count
  } else {
    # Older terra returns one row per polygon, with a column per class.
    present <- intersect(classes, names(extracted))
    if (!length(present)) {
      stop("Unrecognized forest mask frequency columns: ", paste(names(extracted), collapse = ", "))
    }
    counts[extracted$ID, present] <- as.matrix(extracted[present])
  }

  counts[is.na(counts)] <- 0
  as.data.frame(counts)
}
