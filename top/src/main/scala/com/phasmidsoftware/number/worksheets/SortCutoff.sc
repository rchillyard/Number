/**
  * This worksheet demonstrates the use of Newton's method to solve for the theoretical cutoff value
  * for transitioning between MergeSort and InsertionSort algorithms based on the
  * estimated number of comparisons performed by each sorting algorithm.
  * If we approximate by solving n^2/4 - n lg n = 0, we get n = 16
  * Here we use a slightly more precise formula and should get the value of 15.24.
  *
  * The models (lg, insertionSortComparisons, mergeSortComparisons, difference and derivative)
  * are in SortCutoffModel, which SortCutoffSpec tests (#721).
  */
import com.phasmidsoftware.number.core.misc.Newton
import com.phasmidsoftware.number.top.SortCutoffModel.*
import scala.util.Try

val newton = Newton(difference, derivative)
val result: Try[Double] = newton.solve(25, 1E-4, 16)
