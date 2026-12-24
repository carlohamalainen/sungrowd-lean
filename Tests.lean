import Sungrowd.Store
import Sungrowd.HttpClient

/-! # Tests that need IO

Run with `lake test`. Each test gets a fresh database in a temporary directory.

`lake test -- <path/to/sungrowd.db>` also loads the intent from that database (read only) and
prints it, e.g. to check a copy of the Go daemon's database. -/

open Sungrowd Sungrowd.Policy Sungrowd.Control

structure Results where
  passed : Nat := 0
  failed : Array String := #[]

abbrev TestM := StateT Results IO

def check (name : String) (ok : Bool) (detail : String := "") : TestM Unit :=
  if ok then modify fun r => { r with passed := r.passed + 1 }
  else do
    IO.eprintln s!"FAIL {name}{if detail.isEmpty then "" else s!": {detail}"}"
    modify fun r => { r with failed := r.failed.push name }

def withStore (k : Store → TestM Unit) : TestM Unit := do
  let dir ← IO.FS.createTempDir
  try k (← Store.open (dir / "test.db"))
  finally IO.FS.removeDirAll dir

/-- The row in the Go repository's own `sungrowd.db`. -/
def goStateJson : String :=
  "{\"charge_window\":{\"enabled\":true,\"start\":\"00:00\",\"end\":\"06:00\",\"charge_watts\":2000,\"max_soc\":100},\"manual_override\":null}"

def storeTests : TestM Unit := do
  withStore fun s => do
    check "fresh database has no intent row" ((← s.intentJson).isNone)
    let i ← s.loadIntent 20
    check "fresh database is the empty intent" (i.toOption == some { window := none, override := none })

  withStore fun s => do
    s.db exec!"INSERT INTO server_state (id, state_json, updated_at)
      VALUES (1, {goStateJson}, '2026-06-10T11:48:27Z')"
    match ← s.loadIntent 20 with
    | .ok { window := some { mode := .fixed p _, maxSOC := 100, .. }, override := none } =>
      check "reads Go's state_json" (p.watts == 2000) s!"watts {p.watts}"
    | other => check "reads Go's state_json" false s!"{repr (other.map (·.window.isSome))}"

  withStore fun s => do
    let bad := "{\"charge_window\": {\"mode\": \"turbo\"}}"
    s.db exec!"INSERT INTO server_state (id, state_json, updated_at)
      VALUES (1, {bad}, '2026-06-10T11:48:27Z')"
    let r ← s.loadIntent 20
    check "a bad row is an error, not a default" (r.toOption.isNone)

  withStore fun s => do
    let i : Intent := { window := none, override := some ⟨.stop, some 1792958400⟩ }
    s.saveIntent i
    check "saveIntent then loadIntent" ((← s.loadIntent 20).toOption == some i)
    s.saveIntent { window := none, override := none }
    check "saveIntent replaces the row" ((← s.intentJson) == some "{}")
    let n ← s.db query!"SELECT count(*) FROM server_state" as Int64
    check "one server_state row" ((← n.toList) == [1])

  withStore fun s => do
    s.saveIntent { window := none, override := some ⟨.selfConsumption, some 1000⟩ }
    let r ← s.updateIntent 20 fun i => { i with override := none }
    check "updateIntent returns the new intent" (r.toOption == some { window := none, override := none })
    check "updateIntent persists" ((← s.loadIntent 20).toOption == some { window := none, override := none })

  withStore fun s => do
    let op : WriteOp := {
      recordedAt := Std.Time.Timestamp.ofSecondsSinceUnixEpoch ⟨1795412249⟩
      before := some #v[2, 204, 3000]
      intended := (Action.charge ⟨500, by decide, by decide⟩).registers
      after := some #v[2, 170, 500]
      outcome := .ok }
    let id ← s.insertControlWrite op
    check "insertControlWrite returns the row id" (id == 1)
    let rows ← s.db query!"SELECT recorded_at, no_op, ok, err,
        json_extract(op_json, '$.intended.forced_power_w') FROM control_write"
      as (String × Int64 × Int64 × Option String × Int64)
    let rows ← rows.toList
    check "control_write row, as Go writes it"
      (rows == [("2026-11-23T05:37:29Z", 0, 1, none, 500)]) s!"{rows}"
    let failed : WriteOp := { op with after := none, outcome := .notSent .timeout }
    discard <| s.insertControlWrite failed
    let errs ← s.db query!"SELECT ok, err FROM control_write WHERE id = 2" as (Int64 × Option String)
    check "a failed write has ok = 0 and its error"
      ((← errs.toList) == [(0, some "control write was not sent (inverter unchanged): timeout")])

  -- Reopening applies the schema again, which must be harmless.
  let dir ← IO.FS.createTempDir
  try
    let s ← Store.open (dir / "test.db")
    s.saveIntent { window := none, override := some ⟨.stop, none⟩ }
    let s' ← Store.open (dir / "test.db")
    check "reopen keeps the data" ((← s'.loadIntent 20).toOption.map (·.override.isSome) == some true)
  finally IO.FS.removeDirAll dir

/-! ## The HTTP client, against loopback servers -/

open Std.Async in
/-- A loopback listener on a free port, and its port. `serve` gets each accepted connection, in a
dedicated task. -/
def withListener (serve : TCP.Socket.Client → Async Unit) (k : UInt16 → TestM Unit) :
    TestM Unit := do
  let server ← TCP.Socket.Server.mk
  server.bind (.v4 ⟨.ofParts 127 0 0 1, 0⟩)
  server.listen 8
  let port := (← server.getSockName).port
  discard <| IO.asTask (prio := .dedicated) (do
    let client ← server.accept.block
    (serve client).block)
  k port

def httpClientTests : TestM Unit := do
  -- A canned response, after reading the request head.
  withListener (fun c => do
      discard <| c.recv? 65536
      c.send "HTTP/1.1 201 Created\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello".toUTF8
      c.shutdown) fun port => do
    match ← (httpRequest "POST" s!"http://127.0.0.1:{port}/t" (body := some "x")).block with
    | .ok r    => check "loopback POST" (r.status == 201 && r.body == "hello") s!"{r.status} {r.body}"
    | .error e => check "loopback POST" false e

  -- A server that accepts and never answers: the library's own deadline ends the request.
  withListener (fun _ => (IO.sleep 2000 : IO Unit)) fun port => do
    let t0 ← IO.monoMsNow
    let r ← (httpRequest "GET" s!"http://127.0.0.1:{port}/" (timeoutS := 1)).block
    let ms := (← IO.monoMsNow) - t0
    check "silent server times out" (r.toOption.isNone && ms < 3000) s!"{ms} ms"

  -- The outer guard, on its own: a stuck action is abandoned, a quick one is returned.
  let t0 ← IO.monoMsNow
  let stuck ← (withTimeout 200 (IO.sleep 1000)).block
  let ms := (← IO.monoMsNow) - t0
  check "withTimeout abandons a stuck action" (stuck.isNone && ms < 1000) s!"{ms} ms"
  check "withTimeout returns a quick result" ((← (withTimeout 1000 (pure 3)).block) == some 3)

  -- Many hung requests in flight must not starve the shared pool (the 2026-12-24 outage: two
  -- were enough on a 2-core host). A listener that never accepts never answers.
  let hole ← Std.Async.TCP.Socket.Server.mk
  hole.bind (.v4 ⟨.ofParts 127 0 0 1, 0⟩)
  hole.listen 8
  let holePort := (← hole.getSockName).port
  for _ in [0:32] do
    discard <| (httpRequest "GET" s!"http://127.0.0.1:{holePort}/" (timeoutS := 3)).asTask
  withListener (fun c => do
      discard <| c.recv? 65536
      c.send "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok".toUTF8
      c.shutdown) fun port => do
    let t0 ← IO.monoMsNow
    let r ← (httpRequest "GET" s!"http://127.0.0.1:{port}/").block
    let ms := (← IO.monoMsNow) - t0
    check "a request beside 32 hung ones" (r.toOption.map (·.status) == some 200 && ms < 2000)
      s!"{ms} ms"

def main (args : List String) : IO UInt32 := do
  let ((), r) ← (do storeTests; httpClientTests).run {}
  IO.println s!"{r.passed} passed, {r.failed.size} failed"
  (← IO.getStdout).flush
  for path in args do
    let s ← Store.open path
    match ← s.loadIntent 20 with
    | .ok i    => IO.println s!"{path}: intent {(Lean.toJson i).compress}"
    | .error e => IO.println s!"{path}: {e}"
  return if r.failed.isEmpty then 0 else 1
