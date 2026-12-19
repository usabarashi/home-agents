---------------------------- MODULE LaunchRecovery ----------------------------
EXTENDS Naturals, TLC, LaunchPolicy

CONSTANTS Tasks, Generations

Phases == {"none", "creating", "running"}
Units == {"absent", "present", "unknown"}
Slots == {"free", "reserved", "destroyfailed"}

VARIABLES phase, accepted, unit, slot, workspace, gen

vars == <<phase, accepted, unit, slot, workspace, gen>>


TypeOK ==
  /\ phase \in [Tasks -> Phases]
  /\ accepted \in [Tasks -> BOOLEAN]
  /\ unit \in [Tasks -> Units]
  /\ slot \in [Tasks -> Slots]
  /\ workspace \in [Tasks -> BOOLEAN]
  /\ gen \in [Tasks -> 0..Generations]

Init ==
  /\ phase = [t \in Tasks |-> "none"]
  /\ accepted = [t \in Tasks |-> FALSE]
  /\ unit = [t \in Tasks |-> "absent"]
  /\ slot = [t \in Tasks |-> "free"]
  /\ workspace = [t \in Tasks |-> FALSE]
  /\ gen = [t \in Tasks |-> 0]

Reserve(t) ==
  /\ slot[t] = "free"
  /\ gen[t] < Generations
  /\ slot' = [slot EXCEPT ![t] = "reserved"]
  /\ gen' = [gen EXCEPT ![t] = gen[t] + 1]
  /\ UNCHANGED <<phase, accepted, unit, workspace>>

Accept(t) ==
  /\ slot[t] = "reserved"
  /\ accepted' = [accepted EXCEPT ![t] = TRUE]
  /\ phase' = [phase EXCEPT ![t] = "creating"]
  /\ workspace' = [workspace EXCEPT ![t] = TRUE]
  /\ UNCHANGED <<unit, slot, gen>>

Reject(t) ==
  /\ slot[t] = "reserved"
  /\ phase[t] = "none"
  /\ slot' = [slot EXCEPT ![t] = "free"]
  /\ UNCHANGED <<phase, accepted, unit, workspace, gen>>

Spawn(t) ==
  /\ phase[t] = "creating"
  /\ unit[t] = "absent"
  /\ unit' = [unit EXCEPT ![t] = "present"]
  /\ phase' = [phase EXCEPT ![t] = "running"]
  /\ UNCHANGED <<accepted, slot, workspace, gen>>

Vanish(t) ==
  /\ phase[t] \in {"creating", "running"}
  /\ unit[t] = "present"
  /\ unit' = [unit EXCEPT ![t] = "absent"]
  /\ UNCHANGED <<phase, accepted, slot, workspace, gen>>

Unreadable(t) ==
  /\ phase[t] \in {"creating", "running"}
  /\ unit[t] \in {"absent", "present"}
  /\ unit' = [unit EXCEPT ![t] = "unknown"]
  /\ UNCHANGED <<phase, accepted, slot, workspace, gen>>

RecoverRemove(t) ==
  /\ phase[t] = "creating"
  /\ CanRemove(accepted[t], unit[t])
  /\ workspace[t] = TRUE
  /\ phase' = [phase EXCEPT ![t] = "none"]
  /\ accepted' = [accepted EXCEPT ![t] = FALSE]
  /\ workspace' = [workspace EXCEPT ![t] = FALSE]
  /\ slot' = [slot EXCEPT ![t] = "free"]
  /\ UNCHANGED <<unit, gen>>

RecoverPreserve(t) ==
  /\ phase[t] \in {"creating", "running"}
  /\ ~(phase[t] = "creating" /\ accepted[t] = TRUE /\ unit[t] = "absent")
  /\ phase' = [phase EXCEPT ![t] = "none"]
  /\ slot' = [slot EXCEPT ![t] = "destroyfailed"]
  /\ UNCHANGED <<accepted, unit, workspace, gen>>

ResolvePreserved(t) ==
  /\ slot[t] = "destroyfailed"
  /\ unit[t] = "absent"
  /\ workspace[t] = TRUE
  /\ phase' = [phase EXCEPT ![t] = "none"]
  /\ accepted' = [accepted EXCEPT ![t] = FALSE]
  /\ workspace' = [workspace EXCEPT ![t] = FALSE]
  /\ slot' = [slot EXCEPT ![t] = "free"]
  /\ UNCHANGED <<unit, gen>>

Next ==
  \/ \E t \in Tasks :
       Reserve(t) \/ Accept(t) \/ Reject(t) \/ Spawn(t) \/ Vanish(t)
       \/ Unreadable(t) \/ RecoverRemove(t) \/ RecoverPreserve(t)
       \/ ResolvePreserved(t)

Spec == Init /\ [][Next]_vars

\* A workspace may disappear only when the accepted Creating launch has
\* confirmed unit absence.  This is the core recovery safety condition.
RemovedOnlyWithEvidence ==
  \A t \in Tasks :
    (workspace[t] = FALSE /\ phase[t] # "none") =>
      ~(accepted[t] = TRUE /\ unit[t] = "present")

PreservedWorkspace ==
  \A t \in Tasks :
    slot[t] = "destroyfailed" => workspace[t] = TRUE

AcceptedHasWorkspace ==
  \A t \in Tasks : accepted[t] = TRUE => workspace[t] = TRUE

FreeSlotHasNoUnit ==
  \A t \in Tasks : slot[t] = "free" => unit[t] = "absent"

UnknownNeverReused ==
  \A t \in Tasks : unit[t] = "unknown" => slot[t] # "free"

=============================================================================
