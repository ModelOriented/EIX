test_that("LightGBM models with mixed tree depths do not fail on rbindlist(treeList)", {
  skip_if_not_installed("lightgbm")
  skip_if_not_installed("Matrix")

  data("HR_data", package = "EIX")
  sm <- Matrix::sparse.model.matrix(left ~ . - 1, data = HR_data)
  train_data <- lightgbm::lgb.Dataset(sm, label = HR_data[, left] == 1)
  params <- list(objective = "binary", num_leaves = 4, min_gain_to_split = 250, verbose = -1)
  lgb_model <- lightgbm::lgb.train(params, train_data, 30)

  dt <- lightgbm::lgb.model.dt.tree(lgb_model)
  node_counts <- as.integer(table(dt$tree_index))
  expect_true(any(node_counts == 3))
  expect_true(any(node_counts > 3))

  tree_list <- EIX:::calculateGain(lgb_model, sm)
  col_counts <- vapply(tree_list, ncol, integer(1))
  expect_length(unique(col_counts), 1L)

  inter <- interactions(lgb_model, sm, option = "interactions")
  expect_s3_class(inter, "interactions")
  expect_true(nrow(inter) > 0)

  pairs <- interactions(lgb_model, sm, option = "pairs")
  expect_s3_class(pairs, "interactions")
  expect_true(nrow(pairs) > 0)

  imp_both <- importance(lgb_model, sm, option = "both")
  expect_s3_class(imp_both, "importance")
  expect_true(nrow(imp_both) > 0)

  imp_inter <- importance(lgb_model, sm, option = "interactions")
  expect_s3_class(imp_inter, "importance")
  expect_true(nrow(imp_inter) > 0)

  lol <- lollipop(lgb_model, sm)
  expect_s3_class(lol, "lollipop")
  expect_equal(length(lol), 2L)
})

test_that("LightGBM models with only depth-1 stumps handle zero interactions cleanly", {
  skip_if_not_installed("lightgbm")
  skip_if_not_installed("Matrix")

  data("HR_data", package = "EIX")
  sm <- Matrix::sparse.model.matrix(left ~ . - 1, data = HR_data)
  train_data <- lightgbm::lgb.Dataset(sm, label = HR_data[, left] == 1)
  params <- list(objective = "binary", num_leaves = 2, verbose = -1)
  lgb_stump <- lightgbm::lgb.train(params, train_data, 10)

  inter <- interactions(lgb_stump, sm, option = "interactions")
  expect_s3_class(inter, "interactions")
  expect_equal(nrow(inter), 0L)
  expect_named(inter, c("Parent", "Child", "sumGain", "frequency"))

  pairs <- interactions(lgb_stump, sm, option = "pairs")
  expect_s3_class(pairs, "interactions")
  expect_equal(nrow(pairs), 0L)
  expect_named(pairs, c("Parent", "Child", "sumGain", "frequency"))

  imp_both <- importance(lgb_stump, sm, option = "both")
  expect_s3_class(imp_both, "importance")
  expect_true(nrow(imp_both) > 0)

  imp_vars <- importance(lgb_stump, sm, option = "variables")
  expect_s3_class(imp_vars, "importance")
  expect_true(nrow(imp_vars) > 0)

  imp_inter <- importance(lgb_stump, sm, option = "interactions")
  expect_s3_class(imp_inter, "importance")
  expect_equal(nrow(imp_inter), 0L)

  lol <- lollipop(lgb_stump, sm)
  expect_s3_class(lol, "lollipop")
  expect_equal(nrow(lol[[2]]), 10L)
})

test_that("XGBoost models with mixed tree depths and all-stump trees work cleanly", {
  skip_if_not_installed("Matrix")

  data("HR_data", package = "EIX")
  sm <- Matrix::sparse.model.matrix(left ~ . - 1, data = HR_data)
  y_fac <- factor(HR_data[, left] == 1)

  xgb_mix <- xgboost::xgboost(
    sm,
    y = y_fac,
    max_depth = 2,
    min_split_loss = 250,
    nrounds = 25,
    objective = "binary:logistic",
    verbosity = 0
  )

  inter_mix <- interactions(xgb_mix, sm, option = "interactions")
  expect_s3_class(inter_mix, "interactions")
  expect_true(nrow(inter_mix) > 0)

  imp_mix <- importance(xgb_mix, sm, option = "both")
  expect_s3_class(imp_mix, "importance")
  expect_true(nrow(imp_mix) > 0)

  lol_mix <- lollipop(xgb_mix, sm)
  expect_s3_class(lol_mix, "lollipop")

  xgb_stump <- xgboost::xgboost(
    sm,
    y = y_fac,
    max_depth = 1,
    nrounds = 10,
    objective = "binary:logistic",
    verbosity = 0
  )

  inter_stump <- interactions(xgb_stump, sm, option = "interactions")
  expect_s3_class(inter_stump, "interactions")
  expect_equal(nrow(inter_stump), 0L)
  expect_named(inter_stump, c("Parent", "Child", "sumGain", "frequency"))

  pairs_stump <- interactions(xgb_stump, sm, option = "pairs")
  expect_s3_class(pairs_stump, "interactions")
  expect_equal(nrow(pairs_stump), 0L)
})
