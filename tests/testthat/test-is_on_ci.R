test_that("use", {
  withr::with_envvar(c(GITHUB_ACTIONS = "true"), {
    expect_true(is_on_github_actions())
    expect_true(is_on_ci())
  })
  withr::with_envvar(c(GITHUB_ACTIONS = NA), {
    expect_false(is_on_github_actions())
    expect_false(is_on_ci())
  })
})
