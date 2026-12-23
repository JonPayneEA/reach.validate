test_that(".check() passes on TRUE and stops with the message, and no call, on anything else", {
  expect_true(.check(TRUE, "unused"))
  for (bad in list(FALSE, NA, NULL, c(TRUE, TRUE))) {
    err <- expect_error(.check(bad, "flow must be numeric"), "^flow must be numeric$")
    expect_null(conditionCall(err))
  }
})
