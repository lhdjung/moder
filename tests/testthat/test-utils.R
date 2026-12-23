
# Test vectors:
list_length <- 50L
list1 <- vector("list", list_length)
modes1_all <- vector("list", list_length)
modes2_all <- modes1_all
modes1_first <- integer(list_length)
modes2_first <- modes1_first

for (i in 1L:list_length) {
  list1[[i]] <- trunc(rnorm(10L, 50L, 5L))
}

for (i in 1L:list_length) {
  modes1_all[[i]]   <- mode_all(list1[[i]])
  modes2_all[[i]]   <- mode_all_if_no_na(list1[[i]])
  modes1_first[[i]] <- mode_first(list1[[i]])
  modes2_first[[i]] <- mode_first_if_no_na(list1[[i]])
}

test_that("`mode_all_if_no_na()` works correctly", {
  expect_equal(modes1_all, modes2_all)
})

test_that("`mode_first_if_no_na()` works correctly", {
  expect_equal(modes1_first, modes2_first)
})

rm(list = ls())


test_that("`check_factor_max_unique()` and `handle_max_unique_input()`
          work correctly", {
  x12_factor <- as.factor(x12)
  x17_factor <- as.factor(x17)
  # Also check that the warning includes the extra part that is conditionally
  # pasted onto the basic part:
  expect_warning(mode_count_range(x12_factor), "this particular case")
  # Also check that the warning does *not* include the extra part; i.e., it ends
  # on the basic part:
  expect_warning(mode_count_range(x17_factor), "are known).$")
  # No warning should be thrown if `max_unique` was set to `"known"`:
  expect_no_warning(mode_count_range(x12_factor, max_unique = "known"))
  expect_no_warning(mode_count_range(x17_factor, max_unique = "known"))
})

test_that("`handle_max_unique_input()` accounts for unused factor levels", {
  x_unused <- factor(c(1:3, NA, NA), levels = 1:5)
  y_unused <- factor(c(1, 2, NA), levels = 1:3)
  z_unused <- factor(c(1, 1, 1, 2, rep(NA, 5)), levels = 1:3)
  expect_equal(handle_max_unique_input(x_unused, "known", 3L, 2L, "test"), 5L)
  expect_equal(mode_count_range(x_unused, max_unique = "known"), c(1L, 5L))
  expect_equal(mode_count(y_unused, max_unique = "known"), NA_integer_)
  expect_equal(mode_count_range(y_unused, max_unique = "known"), c(1L, 3L))
  expect_equal(mode_frequency(y_unused, max_unique = "known"), NA_integer_)
  expect_equal(mode_is_trivial(z_unused, max_unique = "known"), NA)
})

test_that("`decrease_na_amount()` throws an error when it should", {
  expect_error(decrease_na_amount(1:5, na.rm = TRUE,  na.rm.amount = 1))
  expect_error(decrease_na_amount(1:5, na.rm = FALSE, na.rm.amount = 0.5))
})

