--------------------------- MODULE UIMutationFlow ---------------------------
EXTENDS Naturals, FiniteSets

CONSTANTS DraftValues, MaxReqId

VARIABLES
  tag,            \* Disjoint sum-type tag: "Idle" | "Pending" | "Succeeded" | "Failed" | "Conflict"
  inFlight,       \* Number of currently active mutations (0 or 1)
  activeReqId,    \* Monotonic request ID of active mutation (0 when none)
  nextReqId,      \* Next request ID to allocate (1..MaxReqId+1)
  draft,          \* User input currently visible on screen
  submittedDraft, \* Snapshot of draft sent with active or failed/conflicted submission
  lastSubmitted,  \* Payload of most recently dispatched Submit request
  committed,      \* Last server-committed value
  prevCommitted,  \* Prior committed value retained for reversible Undo
  networkReqs,    \* Set of in-flight or abandoned stale request records [id |-> r, val |-> v, prev |-> p]
  modalOpen,      \* Boolean: whether an overlay dialog is open
  focusTarget,    \* Element holding keyboard focus ("trigger" | "row" | "modal")
  savedFocus      \* Element that opened the modal and must regain focus on close

vars == <<tag, inFlight, activeReqId, nextReqId, draft, submittedDraft, lastSubmitted,
          committed, prevCommitted, networkReqs, modalOpen, focusTarget, savedFocus>>

Tags == {"Idle", "Pending", "Succeeded", "Failed", "PartialFailure", "Conflict"}
Triggers == {"trigger", "row"}
FocusTargets == Triggers \cup {"modal"}

Init ==
  /\ tag = "Idle"
  /\ inFlight = 0
  /\ activeReqId = 0
  /\ nextReqId = 1
  /\ draft \in DraftValues
  /\ submittedDraft = draft
  /\ lastSubmitted = draft
  /\ committed = draft
  /\ prevCommitted = draft
  /\ networkReqs = {}
  /\ modalOpen = FALSE
  /\ focusTarget = "trigger"
  /\ savedFocus = "trigger"

EditDraft(v) ==
  /\ tag \in {"Idle", "Failed", "PartialFailure", "Conflict", "Succeeded"}
  /\ tag' = "Idle"
  /\ draft' = v
  /\ submittedDraft' = v
  /\ prevCommitted' = committed
  /\ UNCHANGED <<inFlight, activeReqId, nextReqId, lastSubmitted, committed, networkReqs, modalOpen, focusTarget, savedFocus>>

Submit ==
  /\ tag \in {"Idle", "Failed", "PartialFailure", "Conflict"}
  /\ nextReqId <= MaxReqId
  /\ tag' = "Pending"
  /\ inFlight' = 1
  /\ activeReqId' = nextReqId
  /\ nextReqId' = nextReqId + 1
  /\ submittedDraft' = draft
  /\ lastSubmitted' = draft
  /\ prevCommitted' = committed
  /\ networkReqs' = networkReqs \cup {[id |-> nextReqId, val |-> draft, prev |-> committed]}
  /\ UNCHANGED <<draft, committed, modalOpen, focusTarget, savedFocus>>

\* Client-side cancel/timeout returns UI to Idle keeping user input while leaving the old network request in flight,
\* so out-of-order stale responses can arrive during Idle or during a subsequent Pending(reqId + 1).
CancelPending ==
  /\ tag = "Pending"
  /\ tag' = "Idle"
  /\ inFlight' = 0
  /\ activeReqId' = 0
  /\ draft' = submittedDraft
  /\ UNCHANGED <<nextReqId, submittedDraft, lastSubmitted, committed, prevCommitted, networkReqs, modalOpen, focusTarget, savedFocus>>

DuplicateSubmitBlocked ==
  /\ tag = "Pending"
  /\ UNCHANGED vars

ServerOk(req) ==
  /\ req \in networkReqs
  /\ IF tag = "Pending" /\ req.id = activeReqId
     THEN /\ tag' = "Succeeded"
          /\ inFlight' = 0
          /\ activeReqId' = 0
          /\ draft' = req.val
          /\ submittedDraft' = req.val
          /\ committed' = req.val
          /\ prevCommitted' = req.prev
     ELSE UNCHANGED <<tag, inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>
  /\ networkReqs' = networkReqs \ {req}
  /\ UNCHANGED <<nextReqId, lastSubmitted, modalOpen, focusTarget, savedFocus>>

ServerFail(req) ==
  /\ req \in networkReqs
  /\ IF tag = "Pending" /\ req.id = activeReqId
     THEN /\ tag' = "Failed"
          /\ inFlight' = 0
          /\ activeReqId' = 0
          /\ draft' = submittedDraft
          /\ UNCHANGED <<submittedDraft, committed, prevCommitted>>
     ELSE UNCHANGED <<tag, inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>
  /\ networkReqs' = networkReqs \ {req}
  /\ UNCHANGED <<nextReqId, lastSubmitted, modalOpen, focusTarget, savedFocus>>

ServerPartialFail(req) ==
  /\ req \in networkReqs
  /\ IF tag = "Pending" /\ req.id = activeReqId
     THEN /\ tag' = "PartialFailure"
          /\ inFlight' = 0
          /\ activeReqId' = 0
          /\ draft' = submittedDraft
          /\ UNCHANGED <<submittedDraft, committed, prevCommitted>>
     ELSE UNCHANGED <<tag, inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>
  /\ networkReqs' = networkReqs \ {req}
  /\ UNCHANGED <<nextReqId, lastSubmitted, modalOpen, focusTarget, savedFocus>>

ServerConflict(req) ==
  /\ req \in networkReqs
  /\ IF tag = "Pending" /\ req.id = activeReqId
     THEN /\ tag' = "Conflict"
          /\ inFlight' = 0
          /\ activeReqId' = 0
          /\ draft' = submittedDraft
          /\ UNCHANGED <<submittedDraft, committed, prevCommitted>>
     ELSE UNCHANGED <<tag, inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>
  /\ networkReqs' = networkReqs \ {req}
  /\ UNCHANGED <<nextReqId, lastSubmitted, modalOpen, focusTarget, savedFocus>>

UndoCommit ==
  /\ tag = "Succeeded"
  /\ tag' = "Idle"
  /\ draft' = prevCommitted
  /\ submittedDraft' = prevCommitted
  /\ committed' = prevCommitted
  /\ UNCHANGED <<inFlight, activeReqId, nextReqId, lastSubmitted, prevCommitted, networkReqs, modalOpen, focusTarget, savedFocus>>

DismissSucceeded ==
  /\ tag = "Succeeded"
  /\ tag' = "Idle"
  /\ prevCommitted' = committed
  /\ UNCHANGED <<inFlight, activeReqId, nextReqId, draft, submittedDraft, lastSubmitted, committed, networkReqs, modalOpen, focusTarget, savedFocus>>

ResetFailedToIdle ==
  /\ tag \in {"Failed", "PartialFailure", "Conflict"}
  /\ tag' = "Idle"
  /\ UNCHANGED <<inFlight, activeReqId, nextReqId, draft, submittedDraft, lastSubmitted, committed, prevCommitted, networkReqs, modalOpen, focusTarget, savedFocus>>

OpenModal(trig) ==
  /\ ~modalOpen
  /\ modalOpen' = TRUE
  /\ savedFocus' = trig
  /\ focusTarget' = "modal"
  /\ UNCHANGED <<tag, inFlight, activeReqId, nextReqId, draft, submittedDraft, lastSubmitted, committed, prevCommitted, networkReqs>>

EscapeModal ==
  /\ modalOpen
  /\ modalOpen' = FALSE
  /\ focusTarget' = savedFocus
  /\ UNCHANGED <<tag, inFlight, activeReqId, nextReqId, draft, submittedDraft, lastSubmitted, committed, prevCommitted, networkReqs, savedFocus>>

Next ==
  \/ \E v \in DraftValues : EditDraft(v)
  \/ Submit
  \/ CancelPending
  \/ DuplicateSubmitBlocked
  \/ \E r \in networkReqs : ServerOk(r) \/ ServerFail(r) \/ ServerPartialFail(r) \/ ServerConflict(r)
  \/ UndoCommit
  \/ DismissSucceeded
  \/ ResetFailedToIdle
  \/ \E t \in Triggers : OpenModal(t)
  \/ EscapeModal

Fairness ==
  /\ WF_vars(\E r \in networkReqs : ServerOk(r) \/ ServerFail(r) \/ ServerPartialFail(r) \/ ServerConflict(r))
  /\ WF_vars(DismissSucceeded)
  /\ WF_vars(ResetFailedToIdle)
  /\ WF_vars(EscapeModal)

Spec == Init /\ [][Next]_vars /\ Fairness

TypeOK ==
  /\ tag \in Tags
  /\ inFlight \in Nat
  /\ (tag = "Pending") <=> (inFlight >= 1 /\ activeReqId > 0)
  /\ draft \in DraftValues
  /\ submittedDraft \in DraftValues
  /\ lastSubmitted \in DraftValues
  /\ committed \in DraftValues
  /\ prevCommitted \in DraftValues
  /\ modalOpen \in BOOLEAN
  /\ focusTarget \in FocusTargets
  /\ savedFocus \in Triggers

NoDuplicateInFlight ==
  inFlight <= 1

PreserveInputOnFailure ==
  (tag \in {"Failed", "PartialFailure", "Conflict"}) => (draft = submittedDraft)

StaleResponseNeverMutatesActive ==
  /\ (tag = "Pending" => \E r \in networkReqs : r.id = activeReqId /\ r.val = submittedDraft)
  /\ (tag = "Succeeded" => committed = lastSubmitted)

FocusRestoredWhenClosed ==
  (~modalOpen => focusTarget = savedFocus) /\ (modalOpen => focusTarget = "modal")

EventuallyRecoversToIdle ==
  [](tag \in {"Pending", "Failed", "PartialFailure", "Conflict", "Succeeded"} => <>(tag = "Idle"))

NoModalFocusTrap ==
  [](modalOpen => <> (~modalOpen /\ focusTarget = savedFocus))

=============================================================================
