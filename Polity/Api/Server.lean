import Std.Http
import Polity.Api.Handlers

/-!
# HTTP server

`Std.Http`'s HTTP/1.1 server with one handler: `/api/v1/…` is answered by `Api.handle`, anything
else is a file of the built frontend (`--static`), with `index.html` for every path that is not a
file, so the frontend's own routes survive a reload. The handlers are pure and cheap, so they run on
the connection's task without a pool of their own.
-/

namespace Polity.Api.Server

open Std.Http Std.Http.Server Std.Async Std.Net Lean

structure Options where
  host : String := "127.0.0.1"
  port : UInt16 := 8070
  /-- The built frontend, if it is to be served too. -/
  staticDir : Option System.FilePath := none

private def contentType (path : System.FilePath) : String :=
  match path.extension with
  | some "html" => "text/html; charset=utf-8"
  | some "js" => "text/javascript; charset=utf-8"
  | some "css" => "text/css; charset=utf-8"
  | some "json" => "application/json"
  | some "svg" => "image/svg+xml"
  | some "png" => "image/png"
  | some "ico" => "image/x-icon"
  | some "woff2" => "font/woff2"
  | some "txt" => "text/plain; charset=utf-8"
  | _ => "application/octet-stream"

private def withHeader (b : Response.Builder) (k v : String) : Response.Builder :=
  (b.header? k v).getD b

private def statusOf : Nat → Status
  | 200 => .ok
  | 400 => .badRequest
  | 404 => .notFound
  | 405 => .methodNotAllowed
  | _ => .internalServerError

def jsonResponse (r : Reply) : Async (Response Body.Any) := do
  let b := withHeader (Response.withStatus (statusOf r.status)) "Cache-Control" "no-cache"
  let b := withHeader b "Access-Control-Allow-Origin" "*"
  return ← b.json r.body.compress

/-- A file of the frontend, or `index.html` for a path that is not one. -/
def staticResponse (dir : System.FilePath) (segments : List String) :
    Async (Response Body.Any) := do
  if segments.any fun s => s == ".." || s.contains '/' || s.contains '\\' then
    return ← Response.notFound.text "not found"
  let path := segments.foldl (· / ·) dir
  let file ← if !segments.isEmpty && (← path.isDir) == false && (← path.pathExists) then
      pure path
    else pure (dir / "index.html")
  unless ← file.pathExists do return ← Response.notFound.text "not found"
  let bytes ← IO.FS.readBinFile file
  let cache := if segments.head? == some "assets" then "public, max-age=31536000, immutable"
    else "no-cache"
  let b := withHeader Response.ok "Content-Type" (contentType file)
  let b := withHeader b "Cache-Control" cache
  return ← b.fromBytes bytes

def onRequest (store : Store) (opts : Options) (r : Request Body.Stream) :
    ContextAsync (Response Body.Any) := fun _ => do
  let segments := (r.line.uri.path.toDecodedSegments.filter (· ≠ "")).toList
  let query := r.line.uri.query
  try
    match segments with
    | "api" :: "v1" :: rest =>
      if r.line.method != .get && r.line.method != .head then
        jsonResponse (fail 405 "only GET is supported")
      else jsonResponse (handle store rest fun k => query.get k)
    | "api" :: _ => jsonResponse (fail 404 "not found")
    | _ => match opts.staticDir with
      | some dir => staticResponse dir segments
      | none => Response.notFound.text "no frontend is served: start with --static frontend/dist"
  catch e =>
    IO.eprintln s!"request failed: {e}"
    jsonResponse (fail 500 "internal server error")

/-- Serve until the process is stopped. -/
def run (store : Store) (opts : Options) : IO Unit := Async.block do
  let some ip := IPv4Addr.ofString opts.host
    | throw <| IO.userError s!"not an IPv4 address: {opts.host}"
  let addr : SocketAddress := .v4 { addr := ip, port := opts.port }
  let handler := Handler.ofFns (onRequest store opts) (onFailure := fun _ => pure ())
  let _server ← serve addr handler
  IO.println s!"polity: listening on http://{opts.host}:{opts.port}"
  let waiter ← Signal.Waiter.mk .sigint false
  let _ ← await (← waiter.wait)
  IO.println "polity: stopped"

end Polity.Api.Server
