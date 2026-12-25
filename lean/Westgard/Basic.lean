import Mathlib.Data.Real.Basic
import Mathlib.Tactic.Ring

/-!
# Westgard rules and affine invariance

This file defines the standardised Phase II score and the rule predicates used
in the formal part of the study. The rules are predicates on a finite window of
standardised observations. `Rule2_2s` and `RuleR4s` are stated for a two-point
window; `Rule4_1s` and `Rule10xbar` are stated for an arbitrary list, with the
intended window lengths 4 and 10 respectively.

The main result of the file is that every one of these predicates is invariant
under a simultaneous affine change of units `y ↦ a*y+b`, `μ̂ ↦ a*μ̂+b`,
`σ̂ ↦ a*σ̂` with `a > 0`.
-/

namespace Westgard

/-- Standardised score `(y - μ̂) / σ̂`. -/
noncomputable def stdScore (muHat sigmaHat y : ℝ) : ℝ :=
  (y - muHat) / sigmaHat

/-- Rule `1_ks`: at least one point in the window exceeds `k` in absolute value. -/
def Rule1ks (k : ℝ) (zs : List ℝ) : Prop :=
  ∃ z ∈ zs, k < |z|

/-- Rule `2_2s` on a two-point window: two consecutive points beyond `2s` on
the same side of the mean. -/
def Rule2_2s (zs : List ℝ) : Prop :=
  ∃ z1 z2 : ℝ, zs = [z1, z2] ∧
    ((2 < z1 ∧ 2 < z2) ∨ (z1 < -2 ∧ z2 < -2))

/-- Rule `R_4s` on a two-point window: the range of two consecutive points
exceeds `4s`. -/
def RuleR4s (zs : List ℝ) : Prop :=
  ∃ z1 z2 : ℝ, zs = [z1, z2] ∧ 4 < |z1 - z2|

/-- Rule `4_1s` on a window: every point is beyond `1s` on the same side. -/
def Rule4_1s (zs : List ℝ) : Prop :=
  (∀ z ∈ zs, 1 < z) ∨ (∀ z ∈ zs, z < -1)

/-- Rule `10_xbar` on a window: every point is on the same side of the mean. -/
def Rule10xbar (zs : List ℝ) : Prop :=
  (∀ z ∈ zs, 0 < z) ∨ (∀ z ∈ zs, z < 0)

lemma stdScore_affine (a b muHat sigmaHat y : ℝ) (ha : a ≠ 0) :
    stdScore (a * muHat + b) (a * sigmaHat) (a * y + b) =
      stdScore muHat sigmaHat y := by
  unfold stdScore
  calc
    ((a * y + b) - (a * muHat + b)) / (a * sigmaHat)
        = (a * (y - muHat)) / (a * sigmaHat) := by ring_nf
    _ = (y - muHat) / sigmaHat := by
      exact mul_div_mul_left (y - muHat) sigmaHat ha

lemma zList_affine (a b muHat sigmaHat : ℝ) (ha : a ≠ 0) (ys : List ℝ) :
    ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b)) =
      ys.map (fun y => stdScore muHat sigmaHat y) := by
  exact List.map_congr_left (fun y _ => stdScore_affine a b muHat sigmaHat y ha)

/-- Any predicate on the standardised window is invariant under a common
affine change of units. -/
lemma rule_affine_invariant (P : List ℝ → Prop) {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    P (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      P (ys.map (fun y => stdScore muHat sigmaHat y)) := by
  rw [zList_affine a b muHat sigmaHat (ne_of_gt ha) ys]

/-- Theorem 1, `1_ks`. -/
theorem rule1ks_affine_invariant (k : ℝ) {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    Rule1ks k (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      Rule1ks k (ys.map (fun y => stdScore muHat sigmaHat y)) :=
  rule_affine_invariant (Rule1ks k) ha ys

/-- Theorem 1, `2_2s`. -/
theorem rule2_2s_affine_invariant {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    Rule2_2s (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      Rule2_2s (ys.map (fun y => stdScore muHat sigmaHat y)) :=
  rule_affine_invariant Rule2_2s ha ys

/-- Theorem 1, `R_4s`. -/
theorem ruleR4s_affine_invariant {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    RuleR4s (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      RuleR4s (ys.map (fun y => stdScore muHat sigmaHat y)) :=
  rule_affine_invariant RuleR4s ha ys

/-- Theorem 1, `4_1s`. -/
theorem rule4_1s_affine_invariant {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    Rule4_1s (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      Rule4_1s (ys.map (fun y => stdScore muHat sigmaHat y)) :=
  rule_affine_invariant Rule4_1s ha ys

/-- Theorem 1, `10_xbar`. -/
theorem rule10xbar_affine_invariant {a b muHat sigmaHat : ℝ}
    (ha : 0 < a) (ys : List ℝ) :
    Rule10xbar (ys.map (fun y => stdScore (a * muHat + b) (a * sigmaHat) (a * y + b))) ↔
      Rule10xbar (ys.map (fun y => stdScore muHat sigmaHat y)) :=
  rule_affine_invariant Rule10xbar ha ys

end Westgard
