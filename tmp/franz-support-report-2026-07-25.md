# AllegroServe client: duplicate Host header when caller supplies one
Report to support@franz.com — 2026-07-25 — Dave Cooper, Genworks International

(Supersedes my report of 2026-07-24 on the same issue: that version
quoted code from a third-party AllegroServe derivative rather than
your current sources. Please disregard it in favor of this one, which
is against aserve 1.3.89 as shipped with ACL 11.0 and verified
unchanged in franzinc/aserve git master.)

## Environment

- Allegro CL 11.0, Linux x86-64 (SMP and non-SMP, modern mode)
- AllegroServe 1.3.89, with your patch aserve.002 loaded
  (`net.aserve:*aserve-version*` => `(1 3 89)`)
- The relevant code in `client.cl` is identical in franzinc/aserve
  git master (unchanged since commit fbc7a98, "rfe17444: 1.3.89:
  SD-2279: separate timeout values").

## Problem

`net.aserve.client:make-http-client-request` unconditionally emits its
own `Host:` header. When the caller also supplies a `Host` entry via
the `:headers` argument (the natural way to make vhost-targeted
requests, e.g. testing name-based virtual hosts against a server
reached by IP or as localhost), the caller's header is written later
with the other headers, so the request goes out with TWO `Host` lines.

RFC 9112 section 3.2 (and RFC 7230 section 5.4 before it) requires
exactly one Host field and directs servers to reject messages with
more than one as 400 Bad Request. In practice the duplicate breaks
vhost routing: servers and intermediaries that fold or take the first
Host route the request to the wrong (default) virtual host, and
stricter ones reject it outright.

## Reproduction

Terminal 1 (any raw listener works):

    nc -l 19180

Terminal 2, in a fresh ACL 11.0 image:

    (require :aserve)
    (net.aserve.client:do-http-request
        "http://localhost:19180/probe"
      :headers '(("Host" . "vhost-test.example.com"))
      :timeout 10)

## Observed (verbatim wire capture, aserve 1.3.89)

    GET /probe HTTP/1.1
    Host: localhost:19180
    Connection: close
    Accept: */*
    Host: vhost-test.example.com

## Expected

Exactly one `Host` line: the caller-supplied value when `:headers`
contains one, otherwise the automatically computed `host[:port]`.

## Proposed fix

In `client.cl`, `make-http-client-request`, skip the automatic Host
emission when the caller supplied one (it is still written with the
other headers below). Patch against current git master (applies
identically to 1.3.89):

```diff
--- a/client.cl
+++ b/client.cl
@@ -1201,10 +1201,18 @@
       (if* use-socket then (force-output sock))
   
       ; always send a Host header, required for http/1.1 and a good idea
-      ; for http/1.0
+      ; for http/1.0.  But if the caller supplied a Host header in
+      ; `headers', it is written below with the other headers and we
+      ; must not emit a second one here -- a request must contain
+      ; exactly one Host header field (RFC 9112 section 3.2 /
+      ; RFC 7230 section 5.4).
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
keyword header names, matching how the header-writing loop below
prints them.

Verified with this patch applied (loopback wire captures): with a
caller-supplied Host, exactly one Host line carrying the caller's
value; without one, exactly one automatic `Host: host[:port]` line,
port included for non-default ports. Existing behavior is otherwise
unchanged.

## Secondary observation (separate, lower priority)

On the server side, `read-http-request` folds multiple incoming Host
fields and falls back to the default vhost rather than rejecting with
400 as RFC 9112 section 3.2 directs. Happy to file separately if
useful.

## Contact

Dave Cooper, Genworks International — [support contract number]
