import TransportStd

/-! # An HTTP(S) client, for ntfy, Prometheus and Solcast

`Std` has an HTTP server but no client (and no TLS) yet, so this uses sc-http-lean's
`transport-std` (`Std.Async` sockets, OpenSSL for verified TLS) in-process. Nothing is passed on a
command line, so a secret like Solcast's API key is never visible in `ps`. Everything that talks
HTTP goes through `httpRequest`.

Each request has two bounds. The library's own `deadline` (and `connectTimeout`) is `timeoutS`,
and is what normally ends a slow request, with a typed error. Behind it is an outer guard,
`withTimeout`, `outerGraceS` later: the library does not always honour its connect timeout (we
have seen a connect sit for over 90 s with a 10 s bound), and a daemon must not wait forever. When
the guard fires, the request's thread is abandoned rather than stopped (Lean cannot preempt it);
it ends when the socket call underneath it returns. -/

namespace Sungrowd

structure HttpResponse where
  status : Nat
  body   : String

/-- How long after the library's own deadline the outer guard gives up on a request. -/
def outerGraceS : Nat := 5

/-- `act`'s result, or `none` if it has not finished within `ms`. `act` runs on its own thread, so
a blocked `act` cannot hold up the caller; after a timeout it is left to finish on its own (and
asked to stop, with `IO.cancel`, if it checks). An exception from `act` is rethrown.

The caller polls rather than racing a sleeping timer task: Lean's runtime waits for every task at
exit, and a timer thread asleep for the whole bound would hold up the daemon's shutdown by as
long. (An abandoned `act` still does, until its socket call returns.) -/
def withTimeout (ms : Nat) (act : IO α) : IO (Option α) := do
  let work ← IO.asTask act (prio := .dedicated)
  let deadline := (← IO.monoMsNow) + ms
  while !(← IO.hasFinished work) do
    if (← IO.monoMsNow) ≥ deadline then
      IO.cancel work
      return none
    IO.sleep 20
  match work.get with
  | .ok a    => return some a
  | .error e => throw e

/-- Collect a response: its status and whole body. -/
private partial def drain (ex : TransportStd.Exchange) (status : Nat) (acc : ByteArray) :
    IO (Except String (Nat × ByteArray)) := do
  match ← TransportStd.nextEvent ex with
  | .error e                    => return .error (toString e)
  | .ok none | .ok (some .complete) => return .ok (status, acc)
  | .ok (some (.head h))        => drain ex h.status.code acc
  | .ok (some (.body b))        => drain ex status (acc ++ b)
  | .ok (some (.trailers _))    => drain ex status acc

/-- The request, as sc-http-lean's value. With `query`, its pairs are added to the URL,
percent-encoded. A `User-Agent` is added unless `headers` has one. -/
def buildRequest (method url : String) (headers : List (String × String))
    (query : List (String × String)) (body : Option String) : Except String Http.Request := do
  let some u := Http.Url.parse? url | throw s!"invalid URL: {url}"
  let some m := Http.Method.ofString? method | throw s!"invalid method: {method}"
  let headers := if headers.any (·.1.toLower == "user-agent") then headers
    else headers ++ [("User-Agent", "sungrowd")]
  let hs ← headers.toArray.mapM fun (k, v) =>
    match Http.Header.ofText? k v with
    | .ok h    => pure h
    | .error _ => throw s!"invalid header: {k}"
  return { method := m, url := query.foldl (fun u (k, v) => u.withQuery k v) u, headers := hs,
           body := (body.map String.toUTF8).getD .empty }

#guard (buildRequest "GET" "http://p:9090/api/v1/query" [] [("query", "a b&c")] none).toOption.map
  (·.url.render) == some "http://p:9090/api/v1/query?query=a%20b%26c"
#guard (buildRequest "GET" "no scheme" [] [] none).toOption.isNone
#guard (buildRequest "GET" "https://h/" [("X", "a\r\nInjected: 1")] [] none).toOption.isNone

/-- One request, bounded by `timeoutS` (and, if the library overruns that, by `outerGraceS` more).
Errors are transport failures (connect, TLS, timeout, …); any HTTP status is a response, for the
caller to judge. -/
def httpRequest (method url : String) (headers : List (String × String) := [])
    (query : List (String × String) := []) (body : Option String := none) (timeoutS : Nat := 10) :
    IO (Except String HttpResponse) := do
  let req ← match buildRequest method url headers query body with
    | .ok r    => pure r
    | .error e => return .error e
  let cancel ← TransportStd.Cancel.new
  let bound : Std.Time.Millisecond.Offset := .ofNat (timeoutS * 1000)
  let config : TransportStd.Config :=
    { deadline := some bound, connectTimeout := some bound, cancel := some cancel }
  let run : IO (Except String (Nat × ByteArray)) := do
    match ← TransportStd.exchange config req with
    | .error e => return .error (toString e)
    | .ok ex   => drain ex 0 .empty
  let result ← try withTimeout ((timeoutS + outerGraceS) * 1000) run
    catch e => pure (some (.error (toString e)))
  match result with
  | none =>
    cancel.signal
    return .error s!"no response within {timeoutS + outerGraceS} s (the outer guard)"
  | some (.error e) => return .error e
  | some (.ok (status, bytes)) =>
    let some text := String.fromUTF8? bytes | return .error "the response body is not UTF-8"
    return .ok ⟨status, text⟩

/-- Go's error `snippet`: the first 200 characters of a body. -/
def snippet (s : String) : String := String.ofList (s.toList.take 200)

end Sungrowd
