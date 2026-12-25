import Mathlib.Probability.Moments.Variance
import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.Tactic.Linarith

/-!
# Distribution-free tail bounds (Theorem 4)

This file records Chebyshev/Cantelli's inequality in the form used by the
paper, and the deterministic plug-in comparison: if the Phase I estimates are
within `a` and `b` of the true mean and SD, then a rejection with estimated
threshold `k*σ̂` forces a tail event at the deterministic threshold
`k*(σ-b)-a`.
-/

open MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Westgard

/-- Chebyshev/Cantelli bound for a square-integrable real random variable. -/
theorem cantelli_tail_bound {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {Y : Ω → ℝ} (hY : MemLp Y 2 μ) {c : ℝ}
    (hc : 0 < c) :
    μ {ω | c ≤ |Y ω - μ[Y]|} ≤ ENNReal.ofReal (Var[Y; μ] / c ^ 2) :=
  meas_ge_le_variance_div_sq hY hc

/-- Pointwise real-arithmetic core of the plug-in comparison. -/
lemma plug_in_rejection_imp_tail_pointwise {y muHat sigmaHat mu0 sigma0 a b k : ℝ}
    (hk : 0 ≤ k) (hmu : |muHat - mu0| ≤ a) (hsig : |sigmaHat - sigma0| ≤ b)
    (hrej : k * sigmaHat < |y - muHat|) :
    k * (sigma0 - b) - a < |y - mu0| := by
  have hsig_lower : sigma0 - b ≤ sigmaHat := by
    rw [abs_le] at hsig
    linarith
  have htri : |y - muHat| ≤ |y - mu0| + |mu0 - muHat| := by
    have h := abs_add_le (y - mu0) (mu0 - muHat)
    have hsum : (y - mu0) + (mu0 - muHat) = y - muHat := by ring
    rw [hsum] at h
    exact h
  have hmu' : |mu0 - muHat| ≤ a := by
    simpa [abs_sub_comm] using hmu
  have hk_sig : k * (sigma0 - b) ≤ k * sigmaHat :=
    mul_le_mul_of_nonneg_left hsig_lower hk
  linarith

/-- Almost-everywhere version of the plug-in comparison. -/
theorem plug_in_rejection_imp_tail {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Y muHat sigmaHat : Ω → ℝ}
    {mu0 sigma0 a b k : ℝ}
    (hk : 0 ≤ k)
    (hmuBound : ∀ᵐ ω ∂μ, |muHat ω - mu0| ≤ a)
    (hsigmaBound : ∀ᵐ ω ∂μ, |sigmaHat ω - sigma0| ≤ b) :
    ∀ᵐ ω ∂μ, k * sigmaHat ω < |Y ω - muHat ω| →
      k * (sigma0 - b) - a < |Y ω - mu0| := by
  filter_upwards [hmuBound, hsigmaBound] with ω hmu hsigma hreject
  exact plug_in_rejection_imp_tail_pointwise hk hmu hsigma hreject

/-- Theorem 4, plug-in version: under the deterministic error bounds and
`E[Y]=μ₀`, the probability of a false rejection using the estimated limits is
bounded by the Chebyshev bound at the conservative threshold
`k(σ₀-b)-a`. -/
theorem plug_in_tail_bound {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {Y muHat sigmaHat : Ω → ℝ}
    {mu0 sigma0 a b k : ℝ}
    (hk : 0 ≤ k) (hthreshold : 0 < k * (sigma0 - b) - a)
    (hY_lp : MemLp Y 2 μ) (hmeanY : ∫ ω, Y ω ∂μ = mu0)
    (hmuBound : ∀ᵐ ω ∂μ, |muHat ω - mu0| ≤ a)
    (hsigmaBound : ∀ᵐ ω ∂μ, |sigmaHat ω - sigma0| ≤ b) :
    μ {ω | k * sigmaHat ω < |Y ω - muHat ω|} ≤
      ENNReal.ofReal (Var[Y; μ] / (k * (sigma0 - b) - a) ^ 2) := by
  classical
  let E : Set Ω := {ω | k * sigmaHat ω < |Y ω - muHat ω|}
  let F : Set Ω := {ω | k * (sigma0 - b) - a ≤ |Y ω - mu0|}
  let A : Set Ω := {ω | |muHat ω - mu0| ≤ a} ∩ {ω | |sigmaHat ω - sigma0| ≤ b}
  have hA_ae : ∀ᵐ ω ∂μ, ω ∈ A := by
    filter_upwards [hmuBound, hsigmaBound] with ω hmu hsig
    exact ⟨hmu, hsig⟩
  have hA_null : μ {ω | ¬ (ω ∈ A)} = 0 :=
    (ae_iff (μ := μ) (p := fun ω => ω ∈ A)).mp hA_ae
  have hsub : E ∩ A ⊆ F := by
    intro ω hω
    rcases hω with ⟨hE, hAω⟩
    have hpoint := plug_in_rejection_imp_tail_pointwise hk hAω.1 hAω.2 hE
    simpa [F] using hpoint.le
  have hdiff_zero : μ (E \ F) = 0 := by
    apply measure_mono_null (t := {ω | ¬ (ω ∈ A)})
    · intro ω hω
      by_contra hnot
      have hAω : ω ∈ A := by simpa using hnot
      exact hω.2 (hsub ⟨hω.1, hAω⟩)
    · exact hA_null
  have hE_le_F : μ E ≤ μ F := by
    calc
      μ E ≤ μ (F ∪ (E \ F)) := by
        apply measure_mono
        intro ω hω
        by_cases hF : ω ∈ F
        · exact Or.inl hF
        · exact Or.inr ⟨hω, hF⟩
      _ ≤ μ F + μ (E \ F) := measure_union_le F (E \ F)
      _ = μ F := by rw [hdiff_zero, add_zero]
  have hF_bound : μ F ≤
      ENNReal.ofReal (Var[Y; μ] / (k * (sigma0 - b) - a) ^ 2) := by
    have hc := cantelli_tail_bound hY_lp hthreshold
    simpa [F, hmeanY] using hc
  exact hE_le_F.trans hF_bound

end Westgard
