# A member must be in the same category in a class and its superclasses (#166,
# #168, #172).

for (portable in c(TRUE, FALSE)) {
  test_that(paste0("Members overridden across categories fail (portable = ", portable, ")"), {
    P <- R6Class("P",
      portable = portable,
      public = list(x = 1, m = function() 1),
      private = list(px = 1, pm = function() 1),
      active = list(a = function() 1)
    )
    new_sub <- function(...) {
      R6Class("C", portable = portable, inherit = P, ...)$new()
    }

    # #166: field to method and method to field
    expect_error(
      new_sub(public = list(x = function() 2)),
      "Member 'x' is a public field in superclass 'P' but a public method in subclass 'C'"
    )
    expect_error(
      new_sub(public = list(m = 2)),
      "Member 'm' is a public method in superclass 'P' but a public field in subclass 'C'"
    )
    # #168: public to private
    expect_error(
      new_sub(private = list(x = "B")),
      "Member 'x' is a public field in superclass 'P' but a private field in subclass 'C'"
    )
    expect_error(
      new_sub(private = list(m = function() "B")),
      "Member 'm' is a public method in superclass 'P' but a private method in subclass 'C'"
    )
    # private to public
    expect_error(
      new_sub(public = list(pm = function() "B")),
      "Member 'pm' is a private method in superclass 'P' but a public method in subclass 'C'"
    )
    # #172: public to active, and private to active
    expect_error(
      new_sub(active = list(x = function() 91)),
      "Member 'x' is a public field in superclass 'P' but an active binding in subclass 'C'"
    )
    expect_error(
      new_sub(active = list(px = function() 91)),
      "Member 'px' is a private field in superclass 'P' but an active binding in subclass 'C'"
    )
    # active to public
    expect_error(
      new_sub(public = list(a = 3)),
      "Member 'a' is an active binding in superclass 'P' but a public field in subclass 'C'"
    )

    # Same category is allowed
    expect_no_error(new_sub(
      public = list(x = 2, m = function() 2),
      private = list(px = 2, pm = function() 2),
      active = list(a = function() 2)
    ))
  })

  test_that(paste0("Members of all superclasses are checked (portable = ", portable, ")"), {
    A <- R6Class("A", portable = portable, public = list(x = 1))
    B <- R6Class("B", portable = portable, inherit = A)
    C <- R6Class("C", portable = portable, inherit = B,
      public = list(x = function() 2))
    expect_error(
      C$new(),
      "Member 'x' is a public field in superclass 'A' but a public method in subclass 'C'"
    )
    # A mismatch between two superclasses is reported too
    B2 <- R6Class("B2", portable = portable, inherit = A,
      private = list(x = 3))
    C2 <- R6Class("C2", portable = portable, inherit = B2)
    expect_error(
      C2$new(),
      "Member 'x' is a public field in superclass 'A' but a private field in subclass 'B2'"
    )
  })

  test_that(paste0("$set() triggers the check again (portable = ", portable, ")"), {
    A <- R6Class("A", portable = portable, public = list(x = 1))
    B <- R6Class("B", portable = portable, inherit = A)
    expect_no_error(B$new())
    expect_no_error(B$new())
    B$set("active", "x", function() 2)
    expect_error(
      B$new(),
      "Member 'x' is a public field in superclass 'A' but an active binding in subclass 'B'"
    )
  })

  test_that(paste0("Unnamed superclasses work and are named in errors (portable = ", portable, ")"), {
    A <- R6Class(portable = portable, public = list(x = 1))
    B <- R6Class("B", portable = portable, inherit = A, public = list(y = 2))
    expect_identical(class(B$new()), c("B", "R6"))
    C <- R6Class("C", portable = portable, inherit = A, active = list(x = function() 2))
    expect_error(
      C$new(),
      "Member 'x' is a public field in superclass 'unnamed' but an active binding in subclass 'C'"
    )
  })

  test_that(paste0("finalize() may move from public to private (portable = ", portable, ")"), {
    A <- suppressMessages(
      R6Class("A", portable = portable, public = list(finalize = function() NULL))
    )
    B <- R6Class("B", portable = portable, inherit = A,
      private = list(finalize = function() NULL)
    )
    expect_no_error(suppressMessages(B$new()))
  })
}
