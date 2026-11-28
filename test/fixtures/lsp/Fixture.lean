import Lean

namespace Integration

def double (n : Nat) : Nat := n + n

theorem swap (p q : Prop) (h : p ∧ q) : q ∧ p := by
  constructor
  · exact h.2
  · exact h.1

theorem double_spec (n : Nat) : double n = n + n := by
  rfl

end Integration

#check Integration.double

set_option trace.Meta.synthInstance true in
#synth Inhabited Nat

theorem try_this : 2 + 2 = 4 := by
  exact?

section PanelDemo
open Lean Server

@[server_rpc_method]
def Integration.echoSelection (props : Json) : RequestM (RequestTask Json) :=
  return .pure (Json.mkObj [("text", Json.str s!"selected {(props.getObjValD "selectedLocations").compress}")])

@[widget_module]
def Integration.echoPanel : Widget.Module where
  javascript := "const m=\"Integration.echoSelection\",g='false';export default function(){return null}"

show_panel_widgets [local Integration.echoPanel]

theorem panel_demo (p q : Prop) (hp : p) : p ∨ q := by
  exact Or.inl hp

end PanelDemo
