// chunk to add splines to time series
// given degree of spline.
// Center each person's spline curve around zero and anchor at L_full[s] so
// L_full[s] is person s's exact time-mean ideal point.

for(s in 1:num_legis) {
  vector[T] sp = to_vector(a_raw[s] * B);
  L_tp1[, s] = to_array_1d(L_full[s] + (sp - mean(sp)));
}

}


