#' @title Separating data into custom subsets.
#' @aliases cust.series custom.series cust.subsets
#'
#' @description Splits the data into a customized subsets list.
#'
#' @param data A \code{matrix}, a \code{list} of matrices or a \code{dispRity} object.
#' @param group Either a \code{list} of row numbers or names to be used as different groups, a \code{data.frame} with the same \eqn{k} elements as in \code{data} as rownames, an abundance \code{matrix} (with \code{abundance = TRUE}), a \code{factor} or a \code{logical} vector. If \code{group} is a \code{phylo} object matching \code{data}, groups are automatically generated as clades (and the tree is attached to the resulting \code{dispRity} object).
#' @param tree \code{NULL} (default) or an optional \code{phylo} or \code{multiPhylo} object to be attached to the data.
#' @param dist.data A \code{logical} value indicating whether to treat the data as distance data (\code{TRUE}) or not (\code{FALSE} - default).
#' @param abundance Optional, an abundance data matrix matching the input data (see \code{\link{make.dispRity}} for more details). If the input data contained an abundance matrix already, this one is overridden. If set to \code{NULL} abundance is removed. If the \code{group} argument is an abundance matrix, set \code{abundance = TRUE} to convert it into presence/absence groups.

#'

#' @details
#' Note that every element from the input data can be assigned to multiple groups!
#' 
#' If \code{group} is an abundance \code{"matrix"} with the option \code{abundance = TRUE}, the rows have to be elements corresponding to \code{data} and the columns are different grouping variables (e.g. field sites, etc). The groups are formed based on the species presence based on these grouping variables (e.g. if "site 1" has 1, 0.2, or 8 for "species A", "species A" is added to group "site 1"). The abundance matrix is then automatically recycled as a \code{$abundance} element.
#'
#' @examples
#' ## Generating a dummy ordinated matrix
#' ordinated_matrix <- matrix(data = rnorm(90), nrow = 10)
#' 
#' ## Splitting the ordinated matrix into two groups using row numbers
#' custom.subsets(ordinated_matrix, list(c(1:4), c(5:10)))
#' 
#' ## Splitting the ordinated matrix into three groups using row names
#' ordinated_matrix <- matrix(data = rnorm(90), nrow = 10,
#'      dimnames = list(letters[1:10]))
#' custom.subsets(ordinated_matrix,
#'      list("A" = c("a", "b", "c", "d"), "B" = c("e", "f", "g", "h", "i", "j"),
#'           "C" = c("a", "c", "d", "f", "h")))
#' 
#' ## Splitting the ordinated matrix into four groups using a dataframe
#' groups <- as.data.frame(matrix(data = c(rep(1,5), rep(2,5), rep(c(1,2), 5)),
#'      nrow = 10, ncol = 2, dimnames = list(letters[1:10], c("g1", "g2"))))
#' custom.subsets(ordinated_matrix, groups)
#' 
#' ## Splitting a matrix by clade
#' data(BeckLee_mat50)
#' data(BeckLee_tree)
#' custom.subsets(BeckLee_mat50, group = BeckLee_tree)
#' 
#'
#' @seealso \code{\link{chrono.subsets}}, \code{\link{boot.matrix}}, \code{\link{dispRity}}, \code{\link{crown.stem}}.
#'
#' @author Thomas Guillerme

## DEBUG
# warning("DEBUG cust.subsets")
# source("sanitizing.R")
# source("custom.subsets_fun.R")
# source("dispRity.utilities.R")
# source("dispRity.utilities_fun.R")
# data <- matrix(data = rnorm(90), nrow = 10, ncol = 9, dimnames = list(letters[1:10]))
# group1 <- list("A" = c(1,2,3,4), "B" = c(5,6,7,8,9,10))
# group2 <- list("A" = c("a", "b", "c", "d"), "B" = c(letters[5:10]))
# group3 <- as.data.frame(matrix(data = c(rep(1,5), rep(2,5)), nrow = 10, ncol = 1, dimnames = list(letters[1:10])))

custom.subsets <- function(data, group, tree = NULL, dist.data = FALSE, abundance = NULL) {

    ## Saving the call
    match_call <- match.call()

    ## ----------------------
    ##  SANITIZING
    ## ----------------------
    ## DATA

    ## Recycle abundance if needed
    link_abundance <- FALSE
    if(missing(abundance)) {
        ## Check if data contained a abundance matrix
        if(is(data, "dispRity") && !is.null(data$abundance)) {
            abundance <- data$abundance
        } else {
            abundance <- NULL
        }
    } else {
        abundance <- abundance
        if(is(abundance, "logical") && abundance == TRUE) {
            ## Recycle the abundance matrix from group
            abundance <- group
            ## Binarise the group variable
            group <- apply(group, 2, function(x) return(which(x != 0)))
            ## Record the abundance link
            link_abundance <- TRUE
        }
    }

    ## data must be a matrix
    if(!is.null(tree)) {
        data <- check.dispRity.data(data, tree, returns = c("matrix", "tree", "multi"))
    } else {
        data <- check.dispRity.data(data, returns = c("matrix", "multi"))
    }

    ## If is multi lapply the stuff
    if(((!is.null(data$call$dispRity.multi) && data$call$dispRity.multi) || data$multi)) {
        ## Split the data
        split_data <- dispRity.multi.split(data)
        ## Get only the matrices and/or the trees
        matrices <- unlist(lapply(split_data, `[[`, "matrix"), recursive = FALSE)
        ## Get the trees
        if(!is.null(split_data[[1]]$tree)) {
            tree <- unlist(lapply(split_data, `[[`, "tree"), recursive = FALSE)
        } else {
            tree <- NULL
        }
        ## Apply the custom.subsets
        return(dispRity.multi.apply(matrices, fun = custom.subsets, group = group, tree = tree, dist.data = dist.data))
    } else {
        if(!is.null(tree)) {
            tree <- data$tree
        }
        data <- data$matrix
    }

    ## Check whether it is a distance matrix
    if(check.dist.matrix(data[[1]], just.check = TRUE) && !dist.data) {
        warning("custom.subsets is applied on what seems to be a distance matrix.\nThe resulting matrices won't be distance matrices anymore!\nYou can use dist.data = TRUE, if you want to keep the data as a distance matrix.", call. = FALSE)
    }

    ## Sanitize the group variable
    group_class <- check.class(group, c("matrix", "data.frame", "list", "phylo", "factor", "logical", "character", "integer", "numeric"))
    ## If vector (logical, character, integer, numeric), check for multiple elements
    if(group_class[1] %in% c("logical", "character", "integer", "numeric")) {
        if(length(group) < 2) {
            stop("group argument should contain more than one element.", call. = FALSE)
        }
    }
    if(group_class == "phylo") {
        ## Saving the tree for export
        tree <- group
    }
    ## Set the group.list
    group_list <- set.group.list(group, data, group_class)

    ## Replace nulls by NAs in groups
    group_list <- lapply(group_list, function(x) if(is.null(x)){return(NA)}else{return(x)})

    ## Find empty groups
    if(any(empty_groups <- is.na(group_list))) {
        warning(paste0("The following subset", ifelse(sum(empty_groups) > 1, "s are ", " is "), "empty: ", paste0(names(which(empty_groups)), collapse = ", "), "."))
    }

    ## Check the group list
    group_list <- check.group.list(group_list, data, group_class, match_call)

    ## Make into a subset table
    subsets_list <- lapply(group_list, function(x) list(elements = matrix(x, ncol = 1)))

    ## Attach the tree
    if(group_class == "phylo" || !is.null(tree)) {
        ## Output as a dispRity object (with tree)
        return(make.dispRity(data = data, call = list("subsets" = "customised", "dist.data" = dist.data, link.abundance = link_abundance), subsets = subsets_list, tree = tree, abundance = abundance))
    } else {
        ## Output as a dispRity object
        return(make.dispRity(data = data, call = list("subsets" = "customised", "dist.data" = dist.data, link.abundance = link_abundance), subsets = subsets_list, abundance = abundance))
    }
}