#' @keywords internal
#' @importFrom algebraic.mle mle_numerical numerical_fim
#' @importFrom stats optim rnorm runif
#' @importFrom utils tail
#' @importFrom graphics par plot points abline legend
"_PACKAGE"

#' compositional.mle: Composable MLE Solvers
#'
#' A domain-specific language for maximum likelihood estimation where solvers
#' are first-class composable functions. Following SICP principles, solvers
#' combine via sequential chaining, parallel racing, and iteration to build
#' sophisticated optimization strategies from simple primitives.
#'
#' @section The Problem Abstraction:
#' \code{\link{mle_problem}} encapsulates a statistical estimation problem:
#' \itemize{
#'   \item Log-likelihood function (or a \code{likelihood_model} object)
#'   \item Optional analytic score and Fisher information (computed numerically if not provided)
#'   \item Domain constraints
#'   \item Metadata (parameter names, observation count)
#' }
#'
#' @section Solver Factories:
#' Solver factories return solver functions with signature
#' \code{(problem, theta0, trace) -> solver_result}:
#' \itemize{
#'   \item \code{\link{gradient_ascent}}: First-order gradient method
#'   \item \code{\link{newton_raphson}}: Second-order Newton's method
#'   \item \code{\link{bfgs}}: Quasi-Newton BFGS
#'   \item \code{\link{nelder_mead}}: Derivative-free simplex
#'   \item \code{\link{grid_search}}: Exhaustive grid search
#' }
#'
#' @section Result Objects:
#' All solvers return \code{solver_result} objects (extending
#' \code{algebraic.mle::mle}) with:
#' \itemize{
#'   \item \code{$theta.hat}: MLE estimate
#'   \item \code{$loglike}: Log-likelihood at MLE
#'   \item \code{$solver_info}: Nested list of solver metadata (convergence,
#'     iterations, solver name, trace data)
#' }
#'
#' @section Composition Operators:
#' Combine solvers to build complex strategies:
#' \itemize{
#'   \item \code{\link{\%>>\%}}: Sequential chaining (coarse-to-fine)
#'   \item \code{\link{\%|\%}}: Parallel racing (try multiple, pick best)
#'   \item \code{\link{with_restarts}}: Multiple random starting points
#' }
#'
#' @section Tracing:
#' \code{\link{mle_trace}} configures what to track during optimization
#' (values, path, gradients, timing) for diagnostics and visualization.
#'
#' @examples
#' \donttest{
#' # Define problem
#' set.seed(42)
#' x <- rnorm(100, mean = 5, sd = 2)
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dnorm(x, theta[1], theta[2], log = TRUE)),
#'   constraint = mle_constraint(support = function(theta) theta[2] > 0,
#'                               project = function(theta) c(theta[1], max(theta[2], 1e-8)))
#' )
#'
#' # Simple solve
#' result <- gradient_ascent()(problem, c(0, 1))
#'
#' # Composed strategy: grid -> gradient -> Newton
#' strategy <- grid_search(lower = c(-10, 0.1), upper = c(10, 5), n = 5) %>>%
#'   gradient_ascent() %>>% newton_raphson()
#' result <- strategy(problem, c(0, 1))
#'
#' # Race different methods
#' strategy <- gradient_ascent() %|% bfgs() %|% nelder_mead()
#' result <- strategy(problem, c(0, 1))
#' }
#'
#' @name compositional.mle-package
#' @aliases compositional.mle
NULL
