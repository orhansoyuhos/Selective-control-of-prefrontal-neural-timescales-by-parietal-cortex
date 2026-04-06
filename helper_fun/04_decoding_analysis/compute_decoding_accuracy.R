#' Compute Decoding Accuracy for Detectability or Discriminability
#'
#' Performs k-fold cross-validated decoding. The behavior is controlled by the
#' 'analysis_type' parameter.
#'
#' @param restructured_data A 3D array of neural data (time x features x trials).
#' @param analysis_type A string, either "detectability" (for binary 'in'/'out'
#'   analysis) or "discriminability" (for multi-class analysis).
#' @param labels A factor vector of labels, required for "discriminability" analysis.
#' @param k_fold The number of folds for cross-validation.
#' @param method The classification method ("svm", "lda", or "logistic").
#' @param calculate_distance Logical. If TRUE and type is "detectability", computes
#'   the distance from the decision boundary.
#' @param seed_n A random seed for reproducibility.
#' @return A list with `accuracy` and optional `distances` for each time point.

compute_decoding_accuracy <- function(restructured_data,
                                      analysis_type = "detectability",
                                      labels = NULL,
                                      k_fold = 3,
                                      method = "svm",
                                      calculate_distance = TRUE,
                                      seed_n = NULL) {
  
  # --- Input Validation ---
  if (!analysis_type %in% c("detectability", "discriminability")) {
    stop("`analysis_type` must be either 'detectability' or 'discriminability'.")
  }
  if (analysis_type == "discriminability" && is.null(labels)) {
    stop("`labels` must be provided for 'discriminability' analysis.")
  }
  if (calculate_distance && analysis_type == "discriminability") {
    warning("Distance calculation is only available for 'detectability'. Setting to FALSE.")
    calculate_distance <- FALSE
  }
  
  if (!is.null(seed_n)) set.seed(seed_n)
  
  num_time_points <- dim(restructured_data)[1]
  overall_accuracy <- numeric(num_time_points)
  overall_distances <- if (calculate_distance) numeric(num_time_points) else NULL
  
  for (time_point in 1:num_time_points) {
    feature_data <- restructured_data[time_point, , ]
    
    # Generate or use labels based on the analysis type
    if (analysis_type == "detectability") {
      num_trials <- ncol(feature_data)
      current_labels <- factor(rep(c('in', 'out'), c(num_trials / 2, num_trials / 2)))
    } else { # discriminability
      current_labels <- labels
    }
    
    shuffled_indices <- sample(1:ncol(feature_data))
    data <- feature_data[, shuffled_indices]
    shuffled_labels <- current_labels[shuffled_indices]
    
    fold_accuracies <- numeric(k_fold)
    fold_distances <- if (calculate_distance) numeric(k_fold) else NULL
    folds <- cut(seq(1, ncol(data)), breaks = k_fold, labels = FALSE)
    
    for (j in 1:k_fold) {
      test_indices <- which(folds == j, arr.ind = TRUE)
      train_data <- data[, -test_indices, drop = FALSE]
      test_data <- data[, test_indices, drop = FALSE]
      train_labels <- shuffled_labels[-test_indices]
      test_labels <- shuffled_labels[test_indices]
      
      train_df <- data.frame(t(train_data), Labels = train_labels)
      test_df <- data.frame(t(test_data))
      
      # --- Classifier Section ---
      if (tolower(method) == "svm") {
        model <- e1071::svm(Labels ~ ., data = train_df, kernel = "linear", decision.values = TRUE)
        predictions <- predict(model, test_df, decision.values = TRUE)
        if (calculate_distance) {
          dist_raw <- attr(predictions, "decision.values")
          fold_distances[j] <- mean(abs((dist_raw - mean(dist_raw)) / sd(dist_raw)))
        }
      } else if (tolower(method) == "lda") {
        model <- MASS::lda(Labels ~ ., data = train_df)
        pred_obj <- predict(model, test_df)
        predictions <- pred_obj$class
        if (calculate_distance) {
          fold_distances[j] <- mean(abs(pred_obj$posterior[, 2] - pred_obj$posterior[, 1]))
        }
      } else if (tolower(method) == "logistic") {
        if (analysis_type == "detectability") {
          model <- glm(Labels ~ ., family = binomial(link = "logit"), data = train_df)
          probs <- predict(model, test_df, type = "response")
          predictions <- ifelse(probs > 0.5, levels(current_labels)[2], levels(current_labels)[1])
          if (calculate_distance) fold_distances[j] <- mean(abs(probs - 0.5))
        } else { # discriminability
          model <- nnet::multinom(Labels ~ ., data = train_df, trace = FALSE)
          predictions <- predict(model, test_df, type = "class")
        }
      } else {
        stop("Invalid method specified. Choose 'svm', 'lda', or 'logistic'.")
      }
      
      fold_accuracies[j] <- sum(predictions == test_labels) / length(test_labels)
    }
    
    overall_accuracy[time_point] <- mean(fold_accuracies)
    if (calculate_distance) overall_distances[time_point] <- mean(fold_distances)
  }
  
  if (calculate_distance) {
    return(list(accuracy = overall_accuracy, distances = overall_distances))
  } else {
    return(overall_accuracy)
  }
}