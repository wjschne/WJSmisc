# Package index

## Calendar availability

Find open times in iCalendar (.ics) calendars.

- [`availability()`](https://wjschne.github.io/WJSmisc/reference/availability.md)
  : List open times from a calendar, ready to paste into an email
- [`availability_check()`](https://wjschne.github.io/WJSmisc/reference/availability_check.md)
  : Check what availability() sees in a calendar

## Format numbers

Probabilities, p-values, percentiles, and signed numbers as text.

- [`prob_label()`](https://wjschne.github.io/WJSmisc/reference/prob_label.md)
  : Format numeric probabilities as text labels
- [`p_value_apa()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md)
  [`pvalueAPA()`](https://wjschne.github.io/WJSmisc/reference/p_value_apa.md)
  : APA p-value rounding
- [`proportion_round()`](https://wjschne.github.io/WJSmisc/reference/proportion_round.md)
  : Rounds proportions to significant digits both near 0 and 1
- [`proportion2percentile()`](https://wjschne.github.io/WJSmisc/reference/proportion2percentile.md)
  : Rounds proportions to significant digits both near 0 and 1, then
  converts to percentiles
- [`remove_leading_zero()`](https://wjschne.github.io/WJSmisc/reference/remove_leading_zero.md)
  : Remove leading zero from numbers
- [`signs_centered()`](https://wjschne.github.io/WJSmisc/reference/signs_centered.md)
  : Centering signed numbers

## Correlation matrices

Make, convert, format, and plot correlation matrices.

- [`tri2cor()`](https://wjschne.github.io/WJSmisc/reference/tri2cor.md)
  : Create square correlation matrix from lower triangle
- [`` `cornames<-`() ``](https://wjschne.github.io/WJSmisc/reference/cornames-set.md)
  : Name for square arrays like correlation matrices
- [`cor_text()`](https://wjschne.github.io/WJSmisc/reference/cor_text.md)
  : Format text of a correlation matrix
- [`cor_heat()`](https://wjschne.github.io/WJSmisc/reference/cor_heat.md)
  : Correlation heat plot
- [`cor_ellipse()`](https://wjschne.github.io/WJSmisc/reference/cor_ellipse.md)
  : Generate correlation ellipse data
- [`cor2pcor()`](https://wjschne.github.io/WJSmisc/reference/cor2pcor.md)
  : Converts a correlation matrix to a partial correlation matrix
- [`lm_matrix()`](https://wjschne.github.io/WJSmisc/reference/lm_matrix.md)
  : Regression from correlation matrix

## Factor analysis

Choose the number of factors, plot loadings, and make indicators.

- [`parallel_analysis()`](https://wjschne.github.io/WJSmisc/reference/parallel_analysis.md)
  : ggplot of parallel analysis from the psych package
- [`plot_loading()`](https://wjschne.github.io/WJSmisc/reference/plot_loading.md)
  : Create a plot of factor loadings
- [`make_indicators()`](https://wjschne.github.io/WJSmisc/reference/make_indicators.md)
  : Make latent variable indicators with rbeta_ms function

## Scores and distributions

Standardize scores, estimate true scores, and generate random data.

- [`x2z()`](https://wjschne.github.io/WJSmisc/reference/x2z.md) :
  Convert x to a z-score
- [`multivariate_ci()`](https://wjschne.github.io/WJSmisc/reference/multivariate_ci.md)
  : Generate a multivariate confidence interval for a set of scores
- [`pthreshold()`](https://wjschne.github.io/WJSmisc/reference/pthreshold.md)
  : Probability a true score will be below a threshold
- [`rbeta_ms()`](https://wjschne.github.io/WJSmisc/reference/rbeta_ms.md)
  : Random beta distribution with specified mean and sd

## Teaching plots

Normal curves, moderation effects, and item response functions.

- [`plot_norm()`](https://wjschne.github.io/WJSmisc/reference/plot_norm.md)
  [`plotnorm()`](https://wjschne.github.io/WJSmisc/reference/plot_norm.md)
  : Plot a normal distribution shading below x
- [`plot_moderation()`](https://wjschne.github.io/WJSmisc/reference/plot_moderation.md)
  [`modregplot()`](https://wjschne.github.io/WJSmisc/reference/plot_moderation.md)
  : Simple slopes plot
- [`irt_plot_app()`](https://wjschne.github.io/WJSmisc/reference/irt_plot_app.md)
  : IRT Plot Shiny App

## ggplot2 helpers

Place and size labels, and draw skewed axes.

- [`angle2vjust()`](https://wjschne.github.io/WJSmisc/reference/angle2vjust.md)
  [`angle2hjust()`](https://wjschne.github.io/WJSmisc/reference/angle2vjust.md)
  : Convert angles to ggplot2 hjust and vjust
- [`geom_richlabel()`](https://wjschne.github.io/WJSmisc/reference/geom_richlabel.md)
  : A wrapper for ggtext::geom_richtext
- [`ggtext_size()`](https://wjschne.github.io/WJSmisc/reference/ggtext_size.md)
  : Convert ggplot theme font size to geom_text size
- [`skewed_axis()`](https://wjschne.github.io/WJSmisc/reference/skewed_axis.md)
  : Draw skewed axes in ggplot2

## Text

Wrap, reformat, and retrieve text.

- [`str_wrap_equal()`](https://wjschne.github.io/WJSmisc/reference/str_wrap_equal.md)
  : Wrap sentence strings into lines of roughly equal width
- [`snake2subscript()`](https://wjschne.github.io/WJSmisc/reference/snake2subscript.md)
  : Convert snake case to subscript
- [`get_quote()`](https://wjschne.github.io/WJSmisc/reference/get_quote.md)
  : Retrieve text within a span or div with a named id

## LaTeX and SVG

Write matrices as LaTeX, and save plots and equations as SVG.

- [`latex_array()`](https://wjschne.github.io/WJSmisc/reference/latex_array.md)
  [`latexarray()`](https://wjschne.github.io/WJSmisc/reference/latex_array.md)
  : Make latex array
- [`insert_latex_color()`](https://wjschne.github.io/WJSmisc/reference/insert_latex_color.md)
  : Insert latex colors into a matrix
- [`eqn2svg()`](https://wjschne.github.io/WJSmisc/reference/eqn2svg.md)
  : Convert a LaTeX math formula to an SVG object
- [`ggsvg()`](https://wjschne.github.io/WJSmisc/reference/ggsvg.md) :
  Save a ggplot as an SVG file
- [`pdf2svg()`](https://wjschne.github.io/WJSmisc/reference/pdf2svg.md)
  : Convert a PDF file to SVG

## Vectors, matrices, and angles

Combine vectors, convert tables to matrices, and rotate points.

- [`cross_vectors()`](https://wjschne.github.io/WJSmisc/reference/cross_vectors.md)
  : Create unique combinations of vectors
- [`df2matrix()`](https://wjschne.github.io/WJSmisc/reference/df2matrix.md)
  : Convert data.frame and tibbles to matrices with named rows and
  columns
- [`paste_matrix_from_clipboard()`](https://wjschne.github.io/WJSmisc/reference/paste_matrix_from_clipboard.md)
  : Paste matrix code from clipboard
- [`rotate2dmatrix()`](https://wjschne.github.io/WJSmisc/reference/rotate2dmatrix.md)
  : Rotate a 2-column matrix
- [`vector_angle()`](https://wjschne.github.io/WJSmisc/reference/vector_angle.md)
  : Compute the angle of a vector

## Programming tools

Help with writing, debugging, and testing functions.

- [`attach_function()`](https://wjschne.github.io/WJSmisc/reference/attach_function.md)
  : Converts the default values of a function's arguments to variables
  and attaches them to the global environment
- [`counter()`](https://wjschne.github.io/WJSmisc/reference/counter.md)
  : Create a counter that increments by 1
- [`expect_subset()`](https://wjschne.github.io/WJSmisc/reference/expect_subset.md)
  : Test if all the elements of one vector are a subset of another
