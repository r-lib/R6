# Members must not be overridden by a member of another category (#166, #168,
# #172).

for (portable in c(TRUE, FALSE)) {
  test_that(paste0("Overriding members across categories fails (portable = ", portable, ")"), {
    P <- R6Class("P",
      portable = portable,
      public = list(x = 1, m = function() 1),
      private = list(px = 1, pm = function() 1),
      active = list(a = function() 1)
    )

    # #166: field <-> method are both public, so they are allowed
    C1 <- R6Class("C1", portable = portable, inherit = P,
      public = list(m = 2, x = function() 2))
    expect_no_error(C1$new())

    # #172: public field overridden by active binding
    C2 <- R6Class("C2", portable = portable, inherit = P,
      active = list(x = function() 91))
    expect_error(C2$new(),
      "Member 'x' is public in superclass 'P' but active in subclass 'C2'")

    # active binding overridden by public member
    C3 <- R6Class("C3", portable = portable, inherit = P,
      public = list(a = 3))
    expect_error(C3$new(),
      "Member 'a' is active in superclass 'P' but public in subclass 'C3'")

    # #168: public overridden by private, and the reverse
    C4 <- R6Class("C4", portable = portable, inherit = P,
      private = list(x = "B"))
    expect_error(C4$new(),
      "Member 'x' is public in superclass 'P' but private in subclass 'C4'")
    C5 <- R6Class("C5", portable = portable, inherit = P,
      private = list(m = function() "B"))
    expect_error(C5$new(),
      "Member 'm' is public in superclass 'P' but private in subclass 'C5'")
    C6 <- R6Class("C6", portable = portable, inherit = P,
      public = list(pm = function() "B"))
    expect_error(C6$new(),
      "Member 'pm' is private in superclass 'P' but public in subclass 'C6'")

    # Same category is allowed
    C7 <- R6Class("C7", portable = portable, inherit = P,
      public = list(x = 2), private = list(px = 2), active = list(a = function() 2))
    expect_no_error(C7$new())

    # Grandparent members are checked
    C8 <- R6Class("C8", portable = portable, inherit = P)
    C9 <- R6Class("C9", portable = portable, inherit = C8,
      private = list(x = "B"))
    expect_error(C9$new(),
      "Member 'x' is public in superclass 'P' but private in subclass 'C9'")
  })
}
