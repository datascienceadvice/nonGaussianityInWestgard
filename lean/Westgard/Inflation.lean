import Mathlib.Analysis.Convex.Integral
import Mathlib.Probability.Moments.Variance
import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum

/-!
# Finite-sample inflation from a random scale estimate

The abstract inequality proved here is the analytic core of Theorem 3 in
`plan.txt`. If `h` is convex, antitone on `[0, ∞)` and continuous there, and
`S ≥ 0` has `E[S²] = 1`, then `E[h(S)] ≥ h(1)`. The two applications are:

* `S = S_n / σ`, where `S_n²` is the unbiased sample variance;
* `h(s) = P(|Y - μ| > k σ s)`, the tail probability of a future observation
  around the true mean.

For a symmetric distribution whose density is nonincreasing on `(0, ∞)`, the
function `h` is convex and decreasing (the tail of a nonincreasing density is
convex). The formal proof of that analytic tail-shape lemma is deliberately
kept separate from the probabilistic Jensen step; this file proves the latter
under the shape hypotheses explicitly.
-/

open MeasureTheory ProbabilityTheory

namespace Westgard

/-- Jensen's inequality for a convex, decreasing function of a nonnegative
random variable with second moment one. -/
theorem finite_sample_inflation {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {S : Ω → ℝ} {h : ℝ → ℝ}
    (hS_nonneg : ∀ ω, 0 ≤ S ω)
    (hS_lp : MemLp S 2 μ)
    (hS2 : ∫ ω, (S ω) ^ 2 ∂μ = 1)
    (hh_conv : ConvexOn ℝ (Set.Ici (0 : ℝ)) h)
    (hh_cont : ContinuousOn h (Set.Ici (0 : ℝ)))
    (hh_anti : AntitoneOn h (Set.Ici (0 : ℝ)))
    (hh_int : Integrable (fun ω => h (S ω)) μ) :
    h 1 ≤ ∫ ω, h (S ω) ∂μ := by
  let mS : ℝ := ∫ ω, S ω ∂μ
  have hS_int : Integrable S μ := hS_lp.integrable one_le_two
  have hJ : h mS ≤ ∫ ω, h (S ω) ∂μ := by
    have hconv := hh_conv.map_integral_le (f := S) (s := Set.Ici (0 : ℝ))
      hh_cont isClosed_Ici
      (Filter.Eventually.of_forall fun ω => hS_nonneg ω) hS_int hh_int
    simpa [mS] using hconv
  have hm_nonneg : 0 ≤ mS := integral_nonneg hS_nonneg
  have hS2' : ∫ x, (S ^ 2) x ∂μ = 1 := by
    simpa [Pi.pow_apply] using hS2
  have hvar_nonneg : 0 ≤ Var[S; μ] := variance_nonneg S μ
  rw [variance_eq_sub hS_lp, hS2'] at hvar_nonneg
  have hm_le_one : mS ≤ 1 := by nlinarith
  have h1 : h 1 ≤ h mS := by
    exact hh_anti hm_nonneg (by norm_num) hm_le_one
  exact h1.trans hJ

end Westgard
