# Gendl Lisply Backend

A [Lisply
Backend](https://github.com/genworks/lisply-mcp/BACKEND-REQS.md)
implementation for Gendl that exposes Gendl functionality via HTTP
endpoints, making it accessible as MCP tools for any MCP-capable AI
Agent (i.e. "MCP Client"), such as Claude Desktop, through a [Node.js
middleware](https://github.com/genworks/lisply-mcp) which connects the
MCP protocol to the (simpler) Lisply protocol. This backend only
concerns itself with
[Lisply](https://github.com/genworks/lisply-mcp/BACKEND-REQS.md) and
not MCP directly.

## Overview

This system exposes arbitrary Gendl Lisp evaluation to the [MCP
Wrapper](https://github.com/genworks/lisply-mcp/README.md) via the
[Lisply](https://github.com/genworks/lisply-mcp/BACKEND-REQS.md)
protocol. This package Relies on Gendl's built-in HTTP server to
provide the Lisply interface

## Installation

[Note: If you're running a recent Gendl, the following install step
may not be necessary, as the Lisply Backend (`:gendl-lisply` package)
is now built in to Gendl by default]

1. Place this system where ASDF can find it
2. Load it with:

```lisp
(load-quicklisp)
(pushnew "<path-to-gendl-lisply>" ql:*local-project-directories*)
(ql:quickload :gendl-lisply)
```
Loading the system will also publish the standard endpoints by side-effect. We 
assume you already have your AllegroServe HTTP server accessible 
on http://127.0.0.1:9081 (default HTTP_HOST_PORT)

## Lisply Protocol Endpoints

The system provides the required Lisply protocol endpoints:

- `/lisply/tools/list` - List available tools for Claude
- `/lisply/resources/list` - List available resources (currently empty)
- `/lisply/prompts/list` - List available prompts (currently empty)
- `/lisply/ping-lisp` - Check if the server is accessible (used by ping_lisp tool)
- `/lisply/lisp-eval` - Evaluate Lisp code (used by lisp_eval tool)

These endpoint paths are configurable via variables in the backend
implementation to allow alignment with the MCP wrapper configuration.


## Turning the Endpoints On

The endpoints are opt-in: loading GWL publishes none of them.  An image
that serves an MCP client calls

    (gendl-lisply:enable-lisply!)

once its HTTP servers are up.  That publishes the endpoints on every
server at once and adds them to `gwl:*publishers*`, so every later
server start publishes them too.  The containers built from this
repository do so in `docker/build-build/start-services.lisp`.  Setting
`gendl-lisply:*publish-lisply?*` true before GWL loads has the same
effect for later starts, and `(gendl-lisply:initialize-lisply-endpoints)`
publishes them once, on the servers that exist now.

An application that loads GWL and starts its own servers -- a deployed
web application, for instance -- serves no `/lisply` endpoint unless it
asks for one.


## Securing the Endpoints

`lisp-eval` evaluates any Lisp it is sent, so a server whose port can
be reached by anyone else should require a shared secret.  When
`gendl-lisply:*lisply-secret*` is a non-empty string -- or, when it is
NIL, the environment variable `GENDL_LISPLY_SECRET` is set, or
`GENDL_LISPLY_SECRET_FILE` names a file whose first line is the secret
(all read on each request, the file again whenever it changes, so a
container supplies the secret at run time and rotating it needs no
restart; a named file that cannot be read keeps the endpoints closed) -- every `/lisply`
endpoint answers only a request carrying that value in the
`X-Lisply-Secret` header, and answers 403 to any other.  The one
exception is `/lisply/ping-lisp`, which stays open so that container
healthchecks and monitors need no secret; it answers only `pong`.  With neither
set the endpoints stay open, as before; keep such a server's port off
any network you do not control, and do not route `/lisply` to it from a
public proxy.

Give the MCP wrapper the same value: `--admin-secret-file <file>
--admin-secret-header X-Lisply-Secret` (the wrapper reads the file
itself and re-reads it when it changes), or `--admin-secret <secret>`
(or `LISPLY_ADMIN_SECRET` in its environment), and it sends the header
on every request.

## Using with an AI Agent

See the [lisply-mcp
README](https://github.com/genworks/lisply-mcp/README.md) for how to
configure the wrapper with your AI Agent to use this Gendl
backend. The
[wrapper](https://github.com/genworks/lisply-mcp/scripts/mcp-wrapper.js)
ships with a recent Gendl container image as the default Lisply
backend, so no further configuration should be needed to play with the
below examples. The AI Agent can be prompted to evaluate the
expressions below:

**Syntax Note for the below examples:**

`the` is a referencing macro used to access messages in the
current object (implicit `self`).

`theo` is a synonym for `the-object` and is used to access messages in
an object that you give as an expression, e.g. a variable, as the
first argument to `theo` e.g.: `(theo my-instance total-mass)`

`(the ...)` expands exactly to `(the-object self ...)`


```
(the message-name)            ; message to implicit self, message has no args.
(the (message-name arg1 arg2)) ; implicit self message with args
(theo object message-name)     ; explicit object, message without args.
(theo object (message-name arg1 arg2)) ; explicit object, message with args. 

```


### Creating Objects

```lisp
(let ((box (make-object 'box :length 10 :width 5 :height 3)))
   (theo box length))
```
 
### Sending Messages to Objects (generic boilerplate example)

```lisp
(let ((obj (make-object '<some-object> ...<params as spliced plist>)))
  (theo obj <message-name>))
```

### Sending Messages to Objects With arguments (generic boilerplate example):

```lisp
lisp_eval with :code "(let ((obj (make-object '<some-object> ...<params as spliced plist>)))
                       (theo obj (<message-name> [arg-1] [arg-2] ...)))"
```

## Example HTTP Testing

You can test the endpoints directly:

1. Test the ping endpoint:
   ```
   curl http://127.0.0.1:9081/lisply/ping-lisp
   
   >> pong
   ```

2. Test Lisp evaluation:
   ```
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval \
   -H "Content-Type: application/json" \
   -d '{"code": "(+ 1 2 3)"}'
   
   >> {"success":true,"result":"6","stdout":""}
   ```
   
3. List available tools:
   ```
    curl http://127.0.0.1:9081/lisply/tools/list
	
	>> [available tools list as serialized JSON object]

   ```

## MCP Client (i.e. AI Agent such as Claude Desktop) Configuration

To configure an MCP Client to use this Lisply server, add the
following or similar to your `claude_desktop_config.json` or similar:

### WSL version:
```json
{
  "mcpServers": {
    "gendl": {
      "command": "wsl",
      "args": ["node", "/path/to/lisply-mcp/scripts/mcp-wrapper.js"]
    }
  }
}
```

###  native NodeJS version:
```json
{
  "mcpServers": {
    "gendl": {
      "command": "node",
      "args": ["/path/to/lisply-mcp/scripts/mcp-wrapper.js"]
    }
  }
}
```


## Error Handling and Debugging

The Lisply backend traps any evaluation errors, and returns them in
string form via HTTP responses:

- Success responses include a `success` field set to `true`, along with `result` and `stdout` fields
- Error responses set the `success` field to `false` and include an `error` field with the error message

Interactive Lisp debug levels are not supported in HTTP mode. 

When the MCP wrapper is configured to use stdio mode, and the backend
compliantly supports a REPL as its foreground standard I/O process (as
the standard Gendl containers do), then the LLM will be able to engage
the Lisp in interactive debugging.

## License

This project is licensed under the GNU Affero General Public License
v3.0 (AGPL-3.0).
