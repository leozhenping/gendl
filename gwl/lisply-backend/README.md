# Gendl Lisply Protocol

A Lisply Protocol implementation for Gendl that exposes Gendl functionality via HTTP endpoints, making it accessible as MCP tools for Claude.

## Overview

This package allows you to:

1. Expose Gendl Lisp evaluation to Claude via Lisply protocol
2. Let Claude evaluate arbitrary Lisp code in your Gendl environment
3. Rely on Gendl's built-in HTTP server to provide the Lisply interface

## Installation

[Note: If you're running a recent Gendl, this install step may not be
necessary, as the Lisply Backend (`:gendl-lisply` package) is now
built in to Gendl]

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

## MCP Tools

The Gendl Lisply implementation provides two tools for Claude interaction:

- `ping_lisp` - Check if the Gendl server is accessible
- `lisp_eval` - Evaluate Lisp code in the Gendl environment

## Lisply Protocol Endpoints

The system provides the required Lisply protocol endpoints:

- `/lisply/tools/list` - List available tools for Claude
- `/lisply/resources/list` - List available resources (currently empty)
- `/lisply/prompts/list` - List available prompts (currently empty)
- `/lisply/ping-lisp` - Check if the server is accessible (used by ping_lisp tool)
- `/lisply/lisp-eval` - Evaluate Lisp code (used by lisp_eval tool)

## Architecture

The Lisply implementation consists of:

1. **Lisp server endpoints** - HTTP endpoints that handle requests from Claude
2. **JavaScript wrapper** - Node.js script that translates between Claude's MCP protocol and the Lisp server endpoints
3. **Claude desktop configuration** - Configuration that connects Claude to the Lisply server

The JavaScript wrapper is provided by the [lisply-mcp project](https://github.com/gornskew/lisply-mcp), which is a comprehensive Model Context Protocol (MCP) wrapper designed to connect AI agents to Lisp-speaking backends. This project is maintained separately and provides the necessary translation layer between Claude and the Gendl Lisply backend.

## Using with Claude

You can use the `lisp_eval` tool to accomplish various tasks:

### Listing Objects

```lisp
(lisp_eval "(gendl-objects)")
```

### Creating Objects

```lisp
(lisp_eval "(let ((box (make-object 'box :length 10 :width 5 :height 3)))
             (the id box))")
```

### Sending Messages to Objects

```lisp
(lisp_eval "(let ((obj (lookup-object <object-id>)))
             (the <message-name> obj))")
```

With arguments:

```lisp
(lisp_eval "(let ((obj (lookup-object <object-id>)))
             (the (<message-name> <arg1> <arg2>) obj))")
```

## Example HTTP Testing

You can test the endpoints directly:

1. Test the ping endpoint:
   ```
   GET http://127.0.0.1:9081/lisply/ping-lisp
   ```

2. Test Lisp evaluation:
   ```
   POST http://127.0.0.1:9081/lisply/lisp-eval
   Content-Type: application/json
   
   {"code": "(+ 1 2 3)"}
   ```

3. List available tools:
   ```
   GET http://127.0.0.1:9081/lisply/tools/list
   ```

## Claude Desktop Configuration

To configure Claude Desktop to use this Lisply server, add the following to your `claude_desktop_config.json`:

### WSL version:
```json
{
  "mcpServers": {
    "gendl": {
      "command": "wsl",
      "args": ["node", "/path/to/lisply-mcp/scripts/mcp-wrapper.js"],
      "env": {
        "NODE_ENV": "production",
        "DEBUG": "*"
      },
      "persistent": true,
      "timeout": 60000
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
      "args": ["/path/to/lisply-mcp/scripts/mcp-wrapper.js"],
      "env": {
        "NODE_ENV": "production",
        "DEBUG": "*"
      },
      "persistent": true,
      "timeout": 60000
    }
  }
}
```


## License

This project is licensed under the GNU Affero General Public License v3.0 (AGPL-3.0).
