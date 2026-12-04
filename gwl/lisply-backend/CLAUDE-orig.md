# Lisply Backend Direct Access

## About This Documentation

This documentation covers direct HTTP access to the Gendl lisply-backend service. For MCP-capable environments (like Claude Desktop), consider using the **lisply-mcp** package instead, which provides a more structured interface through the Model Context Protocol.

This guide is for environments where you need to directly communicate with the lisply-backend service, bypassing MCP middleware.

## Common Lisp Service

There is a Common Lisp service running on localhost that handles eval requests.

### Testing the Service

To test the Lisp evaluation service:

```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(+ 1 2 3)"}'
```

Expected response format:
```json
{"success":true,"result":"6","stdout":""}
```

The service expects JSON with a `code` field containing the Lisp expression to evaluate.

**Note:** Do not include the `Content-Type: application/json` header - the service works without it and including it may cause issues with some tools.

**Important for Claude Code:** When using the Bash tool to call the service, the JSON response will be treated as an "error" by default. To properly capture the response, use output redirection:

```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(+ 1 2 3)"}' 2>&1 | cat
```

This captures both stdout and stderr and pipes through cat to display the actual JSON response.

## Gendl Development Workflow

### Loading the Development Environment

1. **Load Quicklisp:**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(load-quicklisp)"}'
   ```

2. **Add local project directory (adjust path as needed):**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(pushnew \"~/projects/gendl/demos/\" ql:*local-project-directories* :test #'\''equalp)"}'
   ```

3. **Load demo systems (examples - adjust names as needed):**
   ```bash
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :wire-world)"}'
   curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :bus)"}'
   ```

### Working with Gendl Applications

**Note:** Package names, system names, and initialization function names will vary depending on your specific Gendl applications. Some common patterns:

- Systems may be loaded with `(ql:quickload :your-system-name)`
- Initialization functions may follow the pattern `(your-package:initialize!)` but this varies
- Not all packages have initialization functions

**Example with demo systems:**
```bash
# Load a demo system
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(ql:quickload :wire-world)"}'

# If the system has an initialization function, it might be called like:
# (wire-world:initialize!)  # if such a function exists
```

### Development Workflow with Update! Links

Gendl web applications include **Update!** and **SetSelf** development links when `gwl:*developing?*` is enabled:

```bash
curl -X POST http://127.0.0.1:9081/lisply/lisp-eval -d '{"code": "(setq gwl:*developing?* t)"}' 2>&1 | cat
```

> **Warning:** development mode opens doors that run code a request
> names to any web page open in the same browser.  While it is on, gwl
> refuses cross-site requests and requests whose Host is a dotted name
> (other than `*.localhost`) not on `gwl:*developing-allowed-hosts*`, so reaching the engine by such
> a name needs that list.  Never turn it on in an engine other machines
> can reach.

**Using the Development Links:**
- **Update!** - Recompiles changed source code and refreshes the page to show updates
- **SetSelf** - Sets the REPL toplevel `*self*` to the current page object for interactive development

**Iterative Development Process:**
1. Make changes to source files (`.lisp`, `.gendl`) 
2. Click **Update!** link on the web page OR use `(the update!)` if self is set via lisp-eval
3. Refresh page to see changes immediately
4. Use **SetSelf** to enable REPL commands like `(the update!)` for faster iteration

This enables rapid prototyping without restarting the entire development environment.

### Testing Web Applications

Use curl to test any page served by your Gendl application:
```bash
curl -s http://localhost:9081/your-app-endpoint | head -20
```

**Development Notes:**
- When testing static assets with `curl -I` (HEAD requests), responses may appear as errors even when assets are serving correctly
- Use `curl -s` for content requests to properly test page functionality
- Static assets may include: CSS, JavaScript, images, and other web resources
- The specific endpoints and structure depend on your particular Gendl application

### Note on Initialization Functions

**Important:** Not all Gendl systems have initialization functions, and those that do may not follow a standard naming convention. Common patterns include:

- `(package-name:initialize!)`
- `(package-name:start)`
- `(package-name:setup)`
- Or custom function names specific to the application

Check the source code or documentation of your specific system to determine the correct initialization approach.