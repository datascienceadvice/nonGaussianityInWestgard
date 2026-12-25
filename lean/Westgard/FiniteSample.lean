import Mathlib.Probability.Independence.Integration
import Mathlib.Probability.Moments.Variance
import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp
import Westgard.Basic

/-!
# Finite-sample decomposition

The main theorem of this file is
`E[(Y - X̄_n)^2] = σ^2 (1 + 1/n)` for independent square-integrable variables
with a common mean `μ` and variance `σ²`. No normality is assumed.
-/

open MeasureTheory ProbabilityTheory
open scoped BigOperators

namespace Westgard

/-- Finite sums of `L²` functions are `L²`. -/
private lemma sum_memLp_two {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsFiniteMeasure μ] {ι : Type*} (s : Finset ι) (X : ι → Ω → ℝ)
    (hX : ∀ i ∈ s, MemLp (X i) 2 μ) :
    MemLp (fun ω => ∑ i ∈ s, X i ω) 2 μ := by
  classical
  induction s using Finset.induction_on with
  | empty =>
      simp
  | insert a s ha ih =>
      have ha' : MemLp (X a) 2 μ := hX a (Finset.mem_insert_self a s)
      have hs : ∀ i ∈ s, MemLp (X i) 2 μ :=
        fun i hi => hX i (Finset.mem_insert_of_mem hi)
      have hsum := ha'.add (ih hs)
      have hsum_eq : (X a + (fun ω => ∑ i ∈ s, X i ω)) =
          (fun ω => X a ω + ∑ i ∈ s, X i ω) := by
        funext ω
        rfl
      have hsum' : MemLp (fun ω => X a ω + ∑ i ∈ s, X i ω) 2 μ := by
        rw [← hsum_eq]
        exact hsum
      simpa [Finset.sum_insert ha] using hsum'

/-- The sample mean of i.i.d. (more generally, pairwise independent) `L²`
variables with variance `σ²` has variance `σ²/n`. -/
theorem variance_sample_mean {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {n : ℕ} (hn : 0 < n) {σ : ℝ}
    (X : Fin n → Ω → ℝ) (hX_lp : ∀ i, MemLp (X i) 2 μ)
    (hpair : Set.Pairwise (↑(Finset.univ : Finset (Fin n)))
      (fun i j => X i ⟂ᵢ[μ] X j))
    (hvarX : ∀ i, Var[X i; μ] = σ ^ 2) :
    Var[fun ω => (∑ i, X i ω) / (n : ℝ); μ] = σ ^ 2 / (n : ℝ) := by
  have hfun : (fun ω => ∑ i, X i ω) = (∑ i, X i) := by
    funext ω
    simp [Finset.sum_apply]
  have hsum_var : Var[fun ω => ∑ i, X i ω; μ] =
      ∑ i, Var[X i; μ] := by
    have h := IndepFun.variance_sum (μ := μ)
      (s := (Finset.univ : Finset (Fin n))) (X := X)
      (fun i _ => hX_lp i) hpair
    rw [← hfun] at h
    exact h
  have hn_ne : (n : ℝ) ≠ 0 := by
    exact_mod_cast (Nat.pos_iff_ne_zero.mp hn)
  calc
    Var[fun ω => (∑ i, X i ω) / (n : ℝ); μ]
        = Var[fun ω => (n : ℝ)⁻¹ * (∑ i, X i ω); μ] := by
          congr 1
          ext ω
          ring
    _ = ((n : ℝ)⁻¹) ^ 2 * Var[fun ω => ∑ i, X i ω; μ] := by
          rw [variance_const_mul]
    _ = ((n : ℝ)⁻¹) ^ 2 * ∑ i, Var[X i; μ] := by rw [hsum_var]
    _ = ((n : ℝ)⁻¹) ^ 2 * ((n : ℝ) * σ ^ 2) := by simp [hvarX]
    _ = σ ^ 2 / (n : ℝ) := by
          field_simp [hn_ne]

/-- For `n > 0`, the sample mean has the same finite mean `μ₀`. -/
theorem integral_sample_mean {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {n : ℕ} (hn : 0 < n)
    (X : Fin n → Ω → ℝ) (hX_lp : ∀ i, MemLp (X i) 2 μ) {mu0 : ℝ}
    (hmeanX : ∀ i, ∫ ω, X i ω ∂μ = mu0) :
    ∫ ω, (∑ i, X i ω) / (n : ℝ) ∂μ = mu0 := by
  have hn_ne : (n : ℝ) ≠ 0 := by
    exact_mod_cast (Nat.pos_iff_ne_zero.mp hn)
  have hint : ∀ i, Integrable (X i) μ :=
    fun i => (hX_lp i).integrable one_le_two
  calc
    ∫ ω, (∑ i, X i ω) / (n : ℝ) ∂μ
        = ∫ ω, (n : ℝ)⁻¹ * (∑ i, X i ω) ∂μ := by
          apply integral_congr_ae
          filter_upwards with ω
          rw [div_eq_inv_mul]
    _ = (n : ℝ)⁻¹ * ∫ ω, (∑ i, X i ω) ∂μ := by
          rw [integral_const_mul]
    _ = (n : ℝ)⁻¹ * (∑ i, ∫ ω, X i ω ∂μ) := by
          rw [integral_finsetSum (Finset.univ) (fun i _ => hint i)]
    _ = (n : ℝ)⁻¹ * ((n : ℝ) * mu0) := by simp [hmeanX]
    _ = mu0 := by field_simp [hn_ne]

/-- A Phase II observation `Y` is independent of the Phase I sample mean. -/
theorem indepFun_phase2_sample_mean {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {n : ℕ}
    (Y : Ω → ℝ) (X : Fin n → Ω → ℝ)
    (hY_meas : Measurable Y) (hX_meas : ∀ i, Measurable (X i))
    (h_indep : iIndepFun
      (fun o : Option (Fin n) => Option.elim o Y X) μ) :
    IndepFun Y (fun ω => (∑ i, X i ω) / (n : ℝ)) μ := by
  classical
  let Z : Option (Fin n) → Ω → ℝ := fun o => Option.elim o Y X
  have hZ_meas : ∀ o, Measurable (Z o) := by
    intro o
    cases o with
    | none => exact hY_meas
    | some i => exact hX_meas i
  let Sset : Finset (Option (Fin n)) := {none}
  let Tset : Finset (Option (Fin n)) := Finset.univ.image some
  have hdisj : Disjoint Sset Tset := by
    simp [Sset, Tset]
  have htuple := iIndepFun.indepFun_finset (f := Z) Sset Tset hdisj h_indep hZ_meas
  let φ : (Sset → ℝ) → ℝ := fun g => g ⟨none, by simp [Sset]⟩
  let ψ : (Tset → ℝ) → ℝ := fun g =>
    (∑ i : Fin n, g ⟨some i, by simp [Tset]⟩) / (n : ℝ)
  have hφ_meas : Measurable φ := by
    dsimp [φ]
    exact measurable_pi_apply _
  have hψ_meas : Measurable ψ := by
    dsimp [ψ]
    fun_prop
  have hπ := htuple.comp hφ_meas hψ_meas
  have hY_eq : φ ∘ (fun (a : Ω) (i : Sset) => Z i a) = Y := by
    funext ω
    simp [φ, Z]
  have hS_eq : ψ ∘ (fun (a : Ω) (i : Tset) => Z i a) =
      fun ω => (∑ i, X i ω) / (n : ℝ) := by
    funext ω
    simp [ψ, Z]
  rw [hY_eq, hS_eq] at hπ
  exact hπ

/-- Abstract MSE identity: if `Y` and `S` are independent, have mean `μ₀`
and variances `σ²` and `σ²/n`, then `E[(Y-S)²] = σ²(1+1/n)`. -/
theorem mse_of_independent_mean {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {n : ℕ} {mu0 σ : ℝ}
    {Y S : Ω → ℝ}
    (hY_lp : MemLp Y 2 μ) (hS_lp : MemLp S 2 μ)
    (hYS_indep : Y ⟂ᵢ[μ] S)
    (hmeanY : ∫ ω, Y ω ∂μ = mu0) (hmeanS : ∫ ω, S ω ∂μ = mu0)
    (hvarY : Var[Y; μ] = σ ^ 2)
    (hvarS : Var[S; μ] = σ ^ 2 / (n : ℝ)) :
    ∫ ω, (Y ω - S ω) ^ 2 ∂μ = σ ^ 2 * (1 + 1 / (n : ℝ)) := by
  have hY2 : ∫ ω, Y ω ^ 2 ∂μ = σ ^ 2 + mu0 ^ 2 := by
    have hv := hvarY
    rw [variance_eq_sub hY_lp, hmeanY] at hv
    have hv' : (∫ ω, Y ω ^ 2 ∂μ) - mu0 ^ 2 = σ ^ 2 := by
      simpa [Pi.pow_apply] using hv
    linarith
  have hS2 : ∫ ω, S ω ^ 2 ∂μ = σ ^ 2 / (n : ℝ) + mu0 ^ 2 := by
    have hv := hvarS
    rw [variance_eq_sub hS_lp, hmeanS] at hv
    have hv' : (∫ ω, S ω ^ 2 ∂μ) - mu0 ^ 2 = σ ^ 2 / (n : ℝ) := by
      simpa [Pi.pow_apply] using hv
    linarith
  have hYS : ∫ ω, Y ω * S ω ∂μ = mu0 * mu0 := by
    have h := hYS_indep.integral_mul_eq_mul_integral
      hY_lp.aestronglyMeasurable hS_lp.aestronglyMeasurable
    simpa [Pi.mul_apply, hmeanY, hmeanS] using h
  have hY_int : Integrable Y μ := hY_lp.integrable one_le_two
  have hS_int : Integrable S μ := hS_lp.integrable one_le_two
  have hYS_int : Integrable (fun ω => Y ω * S ω) μ :=
    hYS_indep.integrable_mul hY_int hS_int
  have hY2_int : Integrable (fun ω => Y ω ^ 2) μ := hY_lp.integrable_sq
  have hS2_int : Integrable (fun ω => S ω ^ 2) μ := hS_lp.integrable_sq
  have hcross_int : Integrable (fun ω => (-2 : ℝ) * (Y ω * S ω)) μ :=
    hYS_int.const_mul (-2)
  have hmain_int : Integrable (fun ω => Y ω ^ 2 + (-2 : ℝ) * (Y ω * S ω)) μ :=
    hY2_int.add hcross_int
  calc
    ∫ ω, (Y ω - S ω) ^ 2 ∂μ
        = ∫ ω, (Y ω ^ 2 + (-2 : ℝ) * (Y ω * S ω) + S ω ^ 2) ∂μ := by
          apply integral_congr_ae
          filter_upwards with ω
          ring
    _ = (∫ ω, (Y ω ^ 2 + (-2 : ℝ) * (Y ω * S ω)) ∂μ) +
          ∫ ω, S ω ^ 2 ∂μ := by
          exact integral_add hmain_int hS2_int
    _ = ((∫ ω, Y ω ^ 2 ∂μ) +
          ∫ ω, (-2 : ℝ) * (Y ω * S ω) ∂μ) + ∫ ω, S ω ^ 2 ∂μ := by
          rw [integral_add hY2_int hcross_int]
    _ = (∫ ω, Y ω ^ 2 ∂μ) + (-2 : ℝ) * (∫ ω, Y ω * S ω ∂μ) +
          ∫ ω, S ω ^ 2 ∂μ := by
          rw [integral_const_mul]
    _ = σ ^ 2 * (1 + 1 / (n : ℝ)) := by
          rw [hY2, hS2, hYS]
          ring

/-- Theorem 2. For a Phase II observation `Y` independent of a Phase I
sample `X₁,…,Xₙ` of `L²` variables with common mean `μ₀` and variance `σ²`,
`E[(Y - X̄_n)²] = σ²(1 + 1/n)`. -/
theorem finite_sample_mse {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {n : ℕ} (hn : 0 < n) {mu0 σ : ℝ}
    (Y : Ω → ℝ) (X : Fin n → Ω → ℝ)
    (hY_lp : MemLp Y 2 μ) (hX_lp : ∀ i, MemLp (X i) 2 μ)
    (hY_meas : Measurable Y) (hX_meas : ∀ i, Measurable (X i))
    (h_indep : iIndepFun
      (fun o : Option (Fin n) => Option.elim o Y X) μ)
    (hmeanY : ∫ ω, Y ω ∂μ = mu0)
    (hmeanX : ∀ i, ∫ ω, X i ω ∂μ = mu0)
    (hvarY : Var[Y; μ] = σ ^ 2)
    (hvarX : ∀ i, Var[X i; μ] = σ ^ 2) :
    ∫ ω, (Y ω - (∑ i, X i ω) / (n : ℝ)) ^ 2 ∂μ =
      σ ^ 2 * (1 + 1 / (n : ℝ)) := by
  let S : Ω → ℝ := fun ω => (∑ i, X i ω) / (n : ℝ)
  have hsum_lp : MemLp (fun ω => ∑ i, X i ω) 2 μ :=
    sum_memLp_two Finset.univ X (fun i _ => hX_lp i)
  have hS_lp : MemLp S 2 μ := by
    have hconst := hsum_lp.const_mul ((n : ℝ)⁻¹)
    convert hconst using 1
    ext ω
    dsimp [S]
    ring
  have hS_indep : IndepFun Y S μ :=
    indepFun_phase2_sample_mean Y X hY_meas hX_meas h_indep
  have hmeanS : ∫ ω, S ω ∂μ = mu0 :=
    integral_sample_mean hn X hX_lp hmeanX
  have hpair : Set.Pairwise (↑(Finset.univ : Finset (Fin n)))
      (fun i j => X i ⟂ᵢ[μ] X j) := by
    intro i _ j _ hij
    have h := h_indep.indepFun (i := some i) (j := some j)
      (by intro hEq; apply hij; injection hEq)
    simpa using h
  have hvarS : Var[S; μ] = σ ^ 2 / (n : ℝ) :=
    variance_sample_mean hn X hX_lp hpair hvarX
  have h := mse_of_independent_mean (n := n) hY_lp hS_lp hS_indep hmeanY hmeanS
    hvarY hvarS
  simpa [S] using h

end Westgard
