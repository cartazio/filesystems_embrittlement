/- Author: Carter Schonwald
   An unbounded mathematical lemma for the abstract ancestor collector.
   This is not a refinement proof of the Btrfs C implementation. -/
namespace AncestorClosure

abbrev Nodes (α : Type) := α → Prop

inductive Ancestor (parent : α → α) : α → α → Prop where
  | self (a : α) : Ancestor parent a a
  | step {a d : α} : Ancestor parent a d → Ancestor parent a (parent d)

def includeAncestors (parent : α → α) (name : α) (old : Nodes α) : Nodes α :=
  fun d => old d ∨ Ancestor parent name d

def collect (parent : α → α) : List α → Nodes α → Nodes α
  | [], old => old
  | name :: rest, old => collect parent rest (includeAncestors parent name old)

theorem collect_spec (parent : α → α) (names : List α) (old : Nodes α) (d : α) :
    collect parent names old d ↔
      old d ∨ ∃ name, name ∈ names ∧ Ancestor parent name d := by
  induction names generalizing old with
  | nil => simp [collect]
  | cons name rest ih =>
      simp [collect, ih, includeAncestors, or_and_right, exists_or,
            or_assoc, or_left_comm, or_comm]

theorem all_alias_ancestors_preserved (parent : α → α) (names : List α)
    (old : Nodes α) (name d : α) (member : name ∈ names)
    (ancestor : Ancestor parent name d) :
    collect parent names old d := by
  exact (collect_spec parent names old d).mpr (Or.inr ⟨name, member, ancestor⟩)

theorem collector_is_least (parent : α → α) (names : List α)
    (old target : Nodes α)
    (keepsOld : ∀ d, old d → target d)
    (keepsAncestors : ∀ name, name ∈ names → ∀ d, Ancestor parent name d → target d) :
    ∀ d, collect parent names old d → target d := by
  intro d hd
  rcases (collect_spec parent names old d).mp hd with hOld | ⟨name, member, anc⟩
  · exact keepsOld d hOld
  · exact keepsAncestors name member d anc

#print axioms collect_spec
#print axioms all_alias_ancestors_preserved
#print axioms collector_is_least
end AncestorClosure
