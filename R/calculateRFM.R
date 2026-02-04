#' Calculate RMF
#'
# Description
#' This function calculates an RFM score (recency, frequency, monetary value).
#' It ranks customers based on the three dimensions and gives them a score.
#' The weighted score applies the weights given to the function to the three dimensions.
#' The RFM Group takes the average score and rounds it to the next whole number.
#'
#' @details
#' \code{data} contains transactions data. It must contain a "Customer" variable for unique identification.
#'              A TransDate variable indicatig the transaction date.
#'              A PurchAmount variable specifing the total spending per purchase.
#'
# Arguments
#' @param data takes the input dataset
#' @param weight_r the weight applied to the recency measure
#' @param weight_f weight for frequency
#' @param weight_m weight for transaction amount
#'
# Returned Values
#' @return A table with each customer, their score in each of the 3 dimensions, their \code{weight_r} weighted score and their group.
#'
# Examples
#' @examples
#' calculateRFM(transactions, 0.3, 0.2, 0.5)
#'
#' @export

calculateRFM <- function(data, weight_r, weight_f, weight_m){
  latest_date <- data[,max(TransDate)]
  rfm <- data[, list(Recency = as.numeric(latest_date - max(TransDate)),
                     Frequency = as.numeric(.N),
                     Monetary = mean(PurchAmount)), by = Customer]
  rfm[, r_score := as.numeric(cut2(-Recency, g=3))]
  rfm[, f_score := as.numeric(cut2(Frequency, g=3))]
  rfm[, m_score := as.numeric(cut2(Monetary, g=3))]

  rfm[, Weighted_Score := (weight_r * r_score) + (weight_f * f_score) + (weight_m * m_score)]

  rfm[, Unweighted_Temp := (r_score + f_score + m_score) / 3]
  rfm[, RFM_Group := round(Unweighted_Temp, 0)]

  output_table <- rfm[, list(Customer, r_score, f_score, m_score, Weighted_Score, RFM_Group)]

  return(output_table)
}
