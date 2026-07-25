# aserve client: duplicate Host header when caller supplies one

**Affects:** Franz AllegroServe 1.3.87 (Allegro CL 11.0) 

## Problem

`do-http-request` / `make-http-client-request` always emits a
URI-derived `Host:` header, then writes caller-supplied `:headers`
afterward.  A caller passing `("Host" . "example.com")` in
`:headers` therefore produces a request with **two** Host header
fields — RFC 7230 §5.4 requires exactly one, and requires servers to
reject such requests with 400.  In practice, aserve's own server folds
the two lines into `"host-a, host-b"`, misses the vhost table, and
silently serves the default vhost — so testing virtual-host-scoped
publishes with the aserve client 404s mysteriously.

Overriding Host via `:headers` is the natural (and only) way to test
virtual hosting against localhost; there is no `:host` keyword.

## Fix

Mirror the existing Authorization-header precedent (client.cl ~line
1285, which already checks caller headers to avoid double emission).
Guard the automatic Host emission:

```diff
       ; always send a Host header, required for http/1.1 and a good idea
-      ; for http/1.0
+      ; for http/1.0.  But if the caller supplied a Host header in
+      ; `headers', it is written below with the other headers and we
+      ; must not emit a second one here -- a request must contain
+      ; exactly one Host header field (RFC 7230 section 5.4).
       (net.aserve::maybe-accumulate-log 
        (:xmit-client-request-headers "~s")
-       (if*  (not (eql scheme-default-port  port))
+       (if* (find "host" headers
+                  :key #'car
+                  :test #'(lambda (name key) (string-equal name (string key))))
+          thenret ; caller-supplied Host; written with the other headers
+        elseif (not (eql scheme-default-port  port))
           then (net.aserve::format-dif :xmit-client-request-headers
                                        sock "Host: ~a:~a~a" host port crlf)
           else (net.aserve::format-dif :xmit-client-request-headers
                                        sock "Host: ~a~a" host crlf))
```

The `string-equal`-over-`(string key)` test accepts both string and
keyword header names, matching how the header loop prints them.

## Optional server-side hardening (separate issue)

`read-http-request` (main.cl ~line 2100) could reject requests bearing
multiple Host header fields with 400 per RFC 7230 §5.4, instead of
folding them and silently falling back to the default vhost.

## Status

Applied and tested 2026-07-20: single Host line on the wire whether or
not the caller supplies one; vhost-scoped publishes now reachable from
the client with `:headers (("Host" . "..."))`.

## Addendum 2026-07-25: SBCL read-time failure + Allegro variant

Two findings while extending the patch to Allegro:

1. **The verbatim copy broke SBCL builds at READ time.** The copied
   defun retained Franz's `#+(and allegro (version>= 6 0))` /
   `#+(version>= 6)` external-format stanza. `version>=` is Allegro's
   non-standard feature operator; SBCL validates feature-expression
   operators even inside suppressed (`#+`-failed) reads and signals
   `unknown operator in feature expression` — CCL silently treats
   unknown operators as false, which is why the breakage only showed
   on the SBCL build. zaserve itself only survives these stanzas
   because zacl installs a rewriting readtable at zaserve compile
   time; `gwl/source/aserve-patches.lisp` compiles under the standard
   readtable and gets no such courtesy. Rule for this file: **no
   `(version>= ...)` may appear anywhere in it, even inside guarded
   sections** — resolve them statically when copying from Franz
   sources.

2. **The ACL install tree's `src/aserve/` is older than the shipped
   fasl.** The running ACL 11.0 image loads aserve 1.3.89 (+ patch
   `aserve.002`), whose `make-http-client-request` takes
   `connect-timeout` / `read-timeout` / `write-timeout` keywords
   (added in franzinc/aserve @ fbc7a98, "rfe17444: 1.3.89: SD-2279:
   separate timeout values"). A copy made from the install tree's
   older source dies at runtime with `Illegal keyword :write-timeout`
   when called by the image's own `do-http-request`. The `#+allegro`
   copy in aserve-patches.lisp is therefore taken from
   franzinc/aserve `client.cl` @ fbc7a98 (identical through master as
   of 2026-07-25). **Tripwire: re-verify that copy on any aserve
   version bump** (check `net.aserve:*aserve-version*`).

Verified 2026-07-25 on the elsie fleet: compiles clean on SBCL, CCL,
and both ACL 11.0 SMP/non-SMP backends (all modern-mode, aserve
1.3.89); ASDF-level `:gwl` rebuild passes on SBCL; loopback wire
capture on ACL shows exactly one Host line both with a
caller-supplied Host (caller's value used) and without (automatic
`Host: host:port` emitted, port included for non-default ports).
