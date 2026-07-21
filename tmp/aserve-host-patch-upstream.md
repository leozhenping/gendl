# aserve client: duplicate Host header when caller supplies one

**Affects:** Franz AllegroServe 1.3.87 (Allegro CL 11.0) and the ZACL
portable fork (zaserve, quicklisp aserve-20230618-git).  Identical code
in both.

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

Applied and tested 2026-07-20 against the zaserve checkout running
under CCL in the Gendl stack: single Host line on the wire whether or
not the caller supplies one; vhost-scoped publishes now reachable from
the client with `:headers (("Host" . "..."))`.
