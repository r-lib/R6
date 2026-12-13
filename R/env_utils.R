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

  # Get the generators of all superclasses, nearest first.
  get_superclass_chain <- function(inherit) {
    if (is.null(inherit)) return(NULL)
    c(list(inherit), get_superclass_chain(inherit$get_inherit()))
  }

  # Check that a name is in the same category in a class and in all of its
  # superclasses. `gens` is the list of generators, subclass first. A member
  # that is overridden by a member of another category is silently ignored,
  # or fails with an unclear error, when the object is created.
  check_member_categories <- function(gens) {
    labels <- c(
      public_fields   = "a public field",
      public_methods  = "a public method",
      private_fields  = "a private field",
      private_methods = "a private method",
      active          = "an active binding"
    )
    nms <- character(0)
    cats <- character(0)
    classnames <- character(0)
    for (gen in gens) {
      n <- lapply(names(labels), function(g) names(gen[[g]]))
      nms <- c(nms, unlist(n))
      cats <- c(cats, rep(labels, lengths(n)))
      classname <- if (is.null(gen$classname)) "unnamed" else gen$classname
      classnames <- c(classnames, rep(classname, sum(lengths(n))))
    }

    # finalize() moved from public to private in R6 2.4.0, and both are
    # still supported, so it may differ between a class and its superclass.
    keep <- nms != "finalize"
    nms <- nms[keep]
    cats <- cats[keep]
    classnames <- classnames[keep]

    # Compare each name with its first occurrence, which is the one in the
    # class closest to the subclass.
    first <- match(nms, nms)
    bad <- which(cats != cats[first])
    if (length(bad) != 0) {
      i <- bad[1]
      stop(
        "Member '", nms[i], "' is ", cats[i], " in superclass '",
        classnames[i], "' but ", cats[first[i]], " in subclass '",
        classnames[first[i]], "'. A subclass cannot override a member with ",
        "a member of another category.",
        call. = FALSE
      )
    }
    invisible(TRUE)
  }
})
