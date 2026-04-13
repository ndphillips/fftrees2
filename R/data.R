# data.R
# Dataset documentation for fftrees2.
# ------------------------------------

#' Heart disease dataset (full)
#'
#' A dataset from the Cleveland Clinic Foundation containing 303 patients
#' and 13 predictor variables for diagnosing heart disease.
#'
#' @format A data frame with 303 rows and 14 columns:
#' \describe{
#'   \item{diagnosis}{Logical. TRUE = heart disease present.}
#'   \item{age}{Numeric. Age in years.}
#'   \item{sex}{Numeric. 1 = male, 0 = female.}
#'   \item{cp}{Numeric. Chest pain type (1-4).}
#'   \item{trestbps}{Numeric. Resting blood pressure (mm Hg).}
#'   \item{chol}{Numeric. Serum cholesterol (mg/dl).}
#'   \item{fbs}{Numeric. Fasting blood sugar > 120 mg/dl (1 = true).}
#'   \item{restecg}{Numeric. Resting ECG results (0-2).}
#'   \item{thalach}{Numeric. Maximum heart rate achieved.}
#'   \item{exang}{Numeric. Exercise induced angina (1 = yes).}
#'   \item{oldpeak}{Numeric. ST depression induced by exercise.}
#'   \item{slope}{Numeric. Slope of peak exercise ST segment.}
#'   \item{ca}{Numeric. Number of major vessels colored by fluoroscopy (0-3).}
#'   \item{thal}{Numeric. Thalassemia (3 = normal, 6 = fixed defect, 7 = reversible defect).}
#' }
#'
#' @source UCI Machine Learning Repository.
#' @seealso [heart_train], [heart_test]
"heart_disease"

#' Heart disease training dataset
#'
#' A training subset (150 cases) of the [heart_disease] dataset.
#'
#' @format A data frame with 150 rows and 14 columns. See [heart_disease]
#'   for column descriptions.
#'
#' @seealso [heart_disease], [heart_test]
"heart_train"

#' Heart disease test dataset
#'
#' A test subset (153 cases) of the [heart_disease] dataset.
#'
#' @format A data frame with 153 rows and 14 columns. See [heart_disease]
#'   for column descriptions.
#'
#' @seealso [heart_disease], [heart_train]
"heart_test"

#' Titanic survival dataset
#'
#' Survival data for 2,201 passengers and crew on the Titanic.
#'
#' @format A data frame with 2201 rows and 4 columns:
#' \describe{
#'   \item{survived}{Logical. TRUE = survived.}
#'   \item{class}{Character. Passenger class or crew status.}
#'   \item{age}{Character. "child" or "adult".}
#'   \item{sex}{Character. "male" or "female".}
#' }
#'
#' @source British Board of Trade (1990).
"titanic"
