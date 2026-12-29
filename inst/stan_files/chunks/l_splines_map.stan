// chunk to add splines to time series
// given degree of spline.
// Center the spline curve around zero and anchor at L_full[s] so L_full[s]
// is person s's exact time-mean ideal point. This allows const_type = "persons"
// to identify polarity and location without collinearity with the
// partition-of-unity B-spline basis (rows of B sum to 1 at every t).
{
  vector[T] sp = to_vector(a_raw[s] * B);
  lt = L_full[s] + (sp - mean(sp));
}


