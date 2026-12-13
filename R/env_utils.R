encapsulate({
  # Search a list for all function objects, change the environment for those
  # functions to a target environment, and return the modified list.
  assign_func_envs <- function(objs, target_env) {
    if (is.null(target_env)) return(objs)

    lapply(objs, function(x) {
      if (is.function(x)) environment(x) <- target_env
      x
    })
  }

  # Get names of all superclasses
  get_superclassnames <- function(inherit) {
    if (is.null(inherit)) return(NULL)
    c(inherit$classname, get_superclassnames(inherit$get_inherit()))
  }

  # Wrapper around list2env with a NULL check. In R <3.2.0, if an empty unnamed
  # list is passed to list2env(), it errors. But an empty named list is OK. For
  # R >=3.2.0, this wrapper is not necessary.
  # @param empty_to_null Controls what to do when x is NULL or empty list.
  #   If TRUE, return NULL. If FALSE, return an empty list.
  list2env2 <- function(x, envir = NULL, parent = emptyenv(),
                        hash = (length(x) >  100),
                        size = max(29L, length(x)),
                        empty_to_null = TRUE) {
    if (is.null(envir)) {
      envir <- new.env(hash = hash, parent = parent, size = size)
    }
    if (length(x) == 0) {
      if (empty_to_null)
        return(NULL)
      else
        return(envir)
    }
    list2env(x, envir)
  }
})

# Check that a member is in the same category (public, private, active) in a
# class and its superclasses. A member that is overridden by a member of
# another category is silently ignored or fails with an unclear error when
# the object is created.
check_member_categories <- function(generator) {
  categories <- function(gen) {
    list(
      public  = c(names(gen$public_fields), names(gen$public_methods)),
      private = c(names(gen$private_fields), names(gen$private_methods)),
      active  = names(gen$active)
    )
  }

  gens <- list()
  gen <- generator
  while (!is.null(gen)) {
    gens[[length(gens) + 1L]] <- gen
    gen <- gen$get_inherit()
  }
  cats <- lapply(gens, categories)

  for (i in seq_len(length(gens) - 1L)) {
    for (j in seq(i + 1L, length(gens))) {
      for (sub_cat in names(cats[[i]])) {
        for (super_cat in setdiff(names(cats[[j]]), sub_cat)) {
          dup <- intersect(cats[[i]][[sub_cat]], cats[[j]][[super_cat]])
          if (length(dup) != 0) {
            stop(
              "Member '", dup[1], "' is ", super_cat, " in superclass '",
              gens[[j]]$classname, "' but ", sub_cat, " in subclass '",
              gens[[i]]$classname, "'. A subclass cannot override a member ",
              "with a member of another category (public, private, active).",
              call. = FALSE
            )
          }
        }
      }
    }
  }
  invisible(TRUE)
}
