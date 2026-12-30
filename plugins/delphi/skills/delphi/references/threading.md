# Threading Gotchas

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

### 14.1 `TThread.Queue`/`Synchronize` need a message pump — console apps must call `CheckSynchronize`

Units written for VCL consumers routinely marshal their events to the main thread via
`TThread.Queue`/`Synchronize`. Reused from a **console** program (a test driver, a
simulator, a CLI tool), those callbacks are queued and **never run** — there is no
message loop to drain them. The symptom is deceptive: the actual work succeeds, only the
output stays silent.

```pascal
// Console main loop: drain the queue instead of blocking on Readln
while Now < LDeadline do
  CheckSynchronize(200);
```

Note that a blocking `Readln` has the same effect as no loop at all — it parks the main
thread and the queue never drains.

**How to apply:** Before reusing a VCL-era unit in a console tool, grep it for
`TThread.Queue`/`Synchronize`. If present, the console main loop must call
`CheckSynchronize` periodically.

### 14.2 Never `Synchronize` while holding a lock, or during shutdown

Two deadlocks that look unrelated but share one cause — the main thread and a worker
thread waiting on each other:

1. **`Synchronize` under a held lock.** A worker holding `FLock` calls `Synchronize`; the
   main thread is meanwhile blocked waiting for that same `FLock`. Neither proceeds.
   *Fix:* collect what needs reporting inside the lock, leave the lock, **then**
   synchronise.
2. **`Synchronize` during shutdown.** `TIdTCPServer.Active := False` (and any
   `Thread.WaitFor`) makes the main thread wait for the connection threads — while one of
   them sits in `Synchronize` waiting for that same main thread.
   *Fix:* set a `FShuttingDown` flag and clear the event handlers **before** stopping the
   server; `InvokeOnMainThread` returns without synchronising once the flag is set.

```pascal
procedure TMyServer.StopServers;
begin
  FShuttingDown := True;   // order matters: silence callbacks first,
  FOnLog := nil;           // then wait for the threads
  FServer.Active := False;
end;
```

**How to apply:** Any class that both owns worker threads and raises UI-facing events
needs an explicit shutdown order. Verify it by closing the app while traffic is running —
a clean exit is the test, and a hung process the failure.
