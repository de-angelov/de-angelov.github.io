---
title: "FunScript: Reinventing Functional CoffeeScript"
tags: ["2026", "Programming"]
date: Oct 30, 2026
---

In 2010, <a href="https://coffeescript.org/"><strong>CoffeeScript</strong></a> made a clear pitch: “It’s just JavaScript.” It replaced much of JavaScript’s punctuation-heavy syntax with indentation and concise expressions, while compiling to JavaScript and keeping access to its libraries. ES2015 later added features such as arrow functions and destructuring, but it did not address the type-level and functional patterns explored here.

Today, TypeScript applications can use **Effect**, **ts-pattern**, and **Mutative** for typed effects and errors, dependency injection, schema validation, exhaustive matching, concurrency, and immutable updates. The friction is often in expressing those patterns: generator functions with repeated <code>yield*</code>, chained match calls, separate schema and type declarations, and tagged error classes can make the control flow harder to scan.

A **pit of success** is a design where the usual way of working naturally leads to code that is checked and consistent. It does not guarantee correctness; it makes the supported path easier to follow. For FunScript, that path is to write typed expressions in <code>.fun</code>, use Effect and existing libraries for runtime behavior, and run <code>funscript check</code> to type-check through TypeScript with diagnostics mapped to the source. The formatter and language server support the same syntax, while <code>js</code> and <code>ts { ... }</code> mark code that crosses into JavaScript or TypeScript directly.

**FunScript applies that idea to functional TypeScript:** CoffeeScript-style indentation with an expression-oriented notation, compiled to TypeScript. The goal is to reduce syntax overhead while retaining TypeScript’s checker and the JavaScript ecosystem, without adding a separate runtime.

<p><strong>FunScript is an experimental compiler and toolchain.</strong> This guide summarizes the language and CLI references and links to runnable examples. The linked generated references are the canonical source for syntax and command details.</p>

<details>
<summary>At a glance: design and current status</summary>

<h3>Language and compilation model</h3>

<p>FunScript is an indentation-based source language for TypeScript projects. Files ending in <code>.fun</code> compile to TypeScript; <code>.funx</code> files compile to TSX. TypeScript remains responsible for checking the emitted code, and application dependencies provide runtime behavior.</p>

<ul>
  <li><strong>Effect:</strong> supplies effect values, typed failures, services, layers, concurrency, and resource handling.</li>
  <li><strong>TypeScript:</strong> checks emitted code; compiler diagnostics are mapped to the FunScript source.</li>
  <li><strong>Libraries:</strong> Effect, ts-pattern, Mutative, and other JavaScript packages provide runtime implementations.</li>
  <li><strong>Interop:</strong> <code>js</code> marks Promise and throwing JavaScript calls; <code>ts { ... }</code> embeds TypeScript expressions or types.</li>
</ul>

<p>The compiler includes a formatter, language server, VS Code extension, Vite and Bun integrations, and CLI commands for checking, emitting, building, running, and documenting projects.</p>

<p><a href="https://github.com/de-angelov/funscript">Source repository</a> · <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md">Generated language reference</a> · <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/cli.md">Generated CLI reference</a></p>
</details>

<details>
<summary>Case study: the same login app in Effect and FunScript</summary>

<p>Both repositories implement registration, login, session cookies, logout, and a PostgreSQL-backed protected page. One uses TypeScript directly; the other uses <code>.fun</code>/<code>.funx</code> source compiled to TypeScript/TSX. Both use Effect, though their HTTP and Effect APIs differ.</p>

<h3>Registration flow</h3>

<p>The FunScript handler sequences form decoding, registration, and session creation in an <code>effect</code> block. The shared <code>handleAuthErrors</code> function maps typed failures to HTTP responses:</p>

<pre>
<code class="language-js">
registerHandler = effect {
  credentials &lt;- readRegisterForm
  session &lt;- Auth.register(credentials)
  response &lt;- withSession("/secret", session.token)
  =&gt; response
}
|&gt; handleAuthErrors
</code>
</pre>

<p>The TypeScript handler uses <code>Effect.fn</code> with a generator. The route applies the shared <code>handleAppError</code> handler:</p>

<pre>
<code class="language-ts">
const register = Effect.fn("http.register")(function* () {
  const form = yield* registerCredentials;
  const session = yield* Auth.register(form);
  return yield* withSession("/secret", session.token);
});

HttpRouter.post("/register", handleAppError(register()));
</code>
</pre>

<p>In FunScript, <code>catch</code> matches tagged failures and <code>|&gt;&gt; sync</code> lifts each response constructor into an Effect. In TypeScript, <code>Effect.catchTags</code> selects the same error tags and each handler returns <code>Effect.succeed</code>.</p>

<h3>Source size</h3>

<table>
<thead><tr><th>Scope</th><th>FunScript</th><th>TypeScript + Effect</th><th>Difference</th></tr></thead>
<tbody>
<tr><td>Auth and HTTP modules</td><td>181 lines</td><td>292 lines</td><td>111 fewer (38%)</td></tr>
<tr><td>All application source modules</td><td>492 lines across 8 files</td><td>819 lines across 9 files</td><td>327 fewer (40%)</td></tr>
</tbody>
</table>

<p>Counts use physical lines in <code>src/*.fun</code>/<code>src/*.funx</code> and <code>src/*.ts</code>/<code>src/*.tsx</code>, including blank lines and comments. Generated files, dependencies, and configuration are excluded. The auth/HTTP row counts only <code>auth</code> and <code>http</code>; percentages use the TypeScript count as the denominator.</p>

<p>These counts describe the current repositories; they are not a language-wide benchmark. The implementations differ in HTTP APIs, password hashing, and page/static-file handling, so line counts do not isolate syntax or measure runtime behavior. They show only that these FunScript source files are shorter by this counting method. The compiled output is TypeScript and is checked by TypeScript.</p>

<p>Compare the source directly: <a href="https://github.com/de-angelov/funscript-user-login/blob/main/src/http.fun">FunScript HTTP handlers</a>, <a href="https://github.com/de-angelov/funscript-user-login/blob/main/src/auth.fun">FunScript auth service</a>, <a href="https://github.com/de-angelov/effect-user-login/blob/main/src/http.ts">TypeScript HTTP handlers</a>, and <a href="https://github.com/de-angelov/effect-user-login/blob/main/src/auth.ts">TypeScript auth service</a>.</p>
</details>

<details>
<summary>Language quick reference: bindings, functions, records, and pipelines</summary>

<p>The examples below cover common bindings, function, record, array, and pipeline forms.</p>

<pre>
<code class="language-js">
// Bindings and functions
name = "Ada"
greet = (name: String) => "Hello, {name}!"

// Immutable records and arrays
user = { name, visits: 1 }
users = [user]

// Pipelines pass data from left to right
users
|> filter((u) => u.visits > 0)
|> map((u) => greet(u.name))

// A pipeline can also feed a value into a match
result
|> match
  | Success(value) => "Loaded: {value}"
  | Failure(error) => "Could not load: {error}"
</code>
</pre>

<p>Functions use arrow syntax. A block-bodied function returns its final expression; inside an effect block, <code>=&gt; value</code> returns a value from the block. Records are immutable by default. The compiler resolves an unqualified pipeline stage when the input type identifies a single applicable companion function.</p>

<p><strong>Core syntax:</strong> <code>name = value</code>, <code>(x: Type) =&gt; expression</code>, <code>{ field: value }</code>, <code>match value | Pattern =&gt; result</code>, and <code>value |&gt; function(args)</code>.</p>

<p>See the full <a href="https://github.com/de-angelov/funscript/blob/main/docs/syntax.md">syntax guide</a> and <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md">generated language reference</a>.</p>
</details>

<details>
<summary>Schemas, validation, tagged unions, and domain types</summary>

<p>A <code>schema</code> declaration defines a record, tagged union, refinement, or compile-time type signature. Data schemas generate a TypeScript type and an Effect Schema value.</p>

<pre>
<code class="language-js">
export schema User = {
  id: UUID
  name: NonEmptyString
  nickname: Option&lt;String>
}

export schema Shape =
  | Circle(radius: Number)
  | Rectangle(width: Number, height: Number)

export describe = (shape: Shape) =>
  match shape
    | Circle(radius) => "Circle with radius {radius}"
    | Rectangle(width, height) => "{width} by {height}"
</code>
</pre>

<p>Schema declarations define decoders; they do not validate values until a decode operation runs. Decode untrusted input at the boundary before using it as domain data. Tagged unions can be exhaustively matched, and refinements can enforce constraints such as string length or numeric range.</p>

<p>Reference: <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#schema">schema</a>, <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#schemainput">SchemaInput</a>, and <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/examples.md">schema examples</a>.</p>
</details>

<details>
<summary>Matching, Result, and JavaScript nullish values</summary>

<p><code>match</code> supports tagged variants, records, arrays, literals, guards, or-patterns, and subjectless boolean branches. The compiler checks exhaustiveness when the scrutinee type is known.</p>

<pre>
<code class="language-js">
export describe = (value: Result&lt;String, Error>) =>
  match value
    | Success(text) => "Success: {text}"
    | Failure(error) => "Failure: {error}"
</code>
</pre>

<p>Use Effect <code>Option&lt;A></code> for domain-level absence. At JavaScript boundaries, <code>JSNullish&lt;T></code> describes the raw <code>T | null | undefined</code> value and allows matching the three cases separately:</p>

<pre>
<code class="language-js">
export describe = (value: JSNullish&lt;String>) =>
  match value
    | Success(text) => "Hello, {text}!"
    | Failure(Null) => "Explicitly empty"
    | Failure(Undefined) => "Not provided"
</code>
</pre>

<p>For <code>JSNullish</code>, <code>Success</code> matches the non-nullish value, while <code>Failure(Null)</code> and <code>Failure(Undefined)</code> match the two absence cases. These are compiler patterns, not an Effect <code>Result</code>; the runtime value remains <code>T | null | undefined</code>. The type alias does not validate input. To pass a literal null or undefined to a JavaScript API, write it explicitly in <code>ts { ... }</code>.</p>

<p>Example: <a href="https://github.com/de-angelov/funscript/blob/main/examples/js-nullish.fun">JS nullish matching</a>. See also <a href="https://github.com/de-angelov/funscript/blob/main/docs/optional-arguments.md">optional arguments and JS interop</a>.</p>
</details>

<details>
<summary>Effects, typed errors, catch, services, and layers</summary>

<p><code>Effect&lt;Success, Error, Requirements></code> represents a computation that may fail with <code>Error</code> and requires services from <code>Requirements</code>. An <code>effect</code> block sequences computations with <code>&lt;-</code>; typed failures remain in the error channel.</p>

<pre>
<code class="language-js">
export error ValidationError(message: String)

readUser = (id: String) => effect {
  user &lt;- UserRepo.find(id)
  => user
}

loadUser = (id: String) =>
  readUser(id)
  |> catch
    | ValidationError(cause) =>
        Effect.succeed(fallbackUser(cause.message))
</code>
</pre>

<p><code>catch</code> handles selected tagged failures; unmatched failures propagate. Each branch must return an Effect. It handles the typed failure channel, not defects or fiber interruption. As a pipeline stage, it can be followed by other operations on the recovered Effect.</p>

<p>A <code>service</code> declares an interface to be provided through the Effect context. A <code>Layer</code> supplies its implementation. Service calls inside an effect block add their requirements to the effect's environment type until a layer provides them.</p>

<pre>
<code class="language-js">
export service Greeter
  greet: (name: String) => Effect&lt;String>

export GreeterLive = Layer.succeed(Greeter, {
  greet: (name) => Effect.succeed("Hello, {name}!")
})

export main =
  effect {
    message &lt;- Greeter.greet("Ada")
    => message
  }
  |> provide(GreeterLive)
</code>
</pre>

<p>Examples: <a href="https://github.com/de-angelov/funscript/blob/main/examples/greeter-service.fun">services and layers</a> and <a href="https://github.com/de-angelov/funscript/blob/main/examples/http-forms-cookies.fun">HTTP forms, validation, cookies, and recovery</a>. Reference: <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#catch">catch</a>.</p>
</details>

<details>
<summary>Pipelines and deferred pipelines: <code>|&gt;</code> and <code>|&gt;&gt;</code></summary>

<p><code>|&gt;</code> passes its left operand as an argument to the right-hand function. <code>|&gt;&gt;</code> wraps the left operand in a zero-argument thunk and passes that thunk to the right-hand function.</p>

<pre>
<code class="language-js">
// Ordinary value pipeline
user
|> normalizeName
|> saveUser

// Defer the pipeline until the receiver decides to run it
expensiveLookup(userId)
|> validateLookup
|>> Effect.sync
</code>
</pre>

<p><code>|&gt;&gt;</code> wraps the complete pipeline to its left, so evaluation is deferred until the receiving function invokes the thunk. It replaces an explicit <code>() =&gt; expression</code> at that call site; it does not compose two functions into a new function.</p>

<p>Reference: <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md">language operators</a>. Example: <a href="https://github.com/de-angelov/funscript/blob/main/examples/pipeline-helpers.fun">pipeline helpers</a>.</p>
</details>

<details>
<summary>Immutable updates, controlled mutation, and structured concurrency</summary>

<p>Records and arrays are immutable by default. Use a record spread for a direct update. Use <code>mut</code> for a sequence of draft edits; the compiler emits a Mutative update that returns a changed copy.</p>

<pre>
<code class="language-js">
updatedUser = { ...user, name: "Ada Lovelace" }

updatedTodos = todos
|> mut (draft) =>
  draft[0].completed = true
  draft
</code>
</pre>

<p>Concurrency uses Effect operations. <code>par</code> runs a group of effects concurrently within the enclosing scope and collects their results. For collections, use <code>Effect.forEach</code> or <code>Effect.all</code> with an explicit concurrency setting when work should be bounded.</p>

<p>Reference: <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#mut">mut</a> and <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#par">par</a>.</p>
</details>

<details>
<summary>JavaScript, TypeScript, JSX, and package interop</summary>

<p>Use <code>js</code> in an effect block for Promise-returning or throwing JavaScript APIs. Thrown exceptions and rejected Promises become <code>JsInteropError</code> failures. Nullable or optional results are converted to <code>Option</code> by default; use <code>JSNullish</code> when callers must distinguish null from undefined.</p>

<p>Use <code>ts { ... }</code> to embed TypeScript syntax without a FunScript equivalent. Author JSX components in <code>.funx</code>; the generated TSX is checked against the project's TypeScript and React declarations.</p>

<pre>
<code class="language-js">
fetchData = (url: String) => effect {
  response &lt;- js fetch(url)
  body &lt;- js response.json()
  => body
}

export Label = (props: { text: JSNullish&lt;String> }) =>
  match props.text
    | Success(text) => &lt;span&gt;{text}&lt;/span&gt;
    | Failure(Null) => &lt;span&gt;Explicitly empty&lt;/span&gt;
    | Failure(Undefined) => &lt;span&gt;Not provided&lt;/span&gt;
</code>
</pre>

<p>The Vite plugin compiles <code>.fun</code>/<code>.funx</code> modules. The tooling can generate TypeScript views for other framework integrations and supports Bun builds, esbuild, and the VS Code language server.</p>

<p>Reference: <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#js">js</a>, <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#ts">ts</a>, <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md#jsnullish">JSNullish</a>, and the <a href="https://github.com/de-angelov/funscript/tree/main/editors/vscode">VS Code extension</a>.</p>
</details>

<details>
<summary>CLI and day-to-day tooling</summary>

<p>CLI commands cover project setup, type checking, formatting, compilation, execution, testing, documentation, and the language server. Development servers and package scripts remain part of the surrounding Node, Vite, Vitest, or Bun toolchain.</p>

<table>
<thead><tr><th>Command</th><th>Use</th></tr></thead>
<tbody>
<tr><td><code>funscript init</code></td><td>Scaffold a project from a template.</td></tr>
<tr><td><code>funscript check</code></td><td>Type-check source and optionally apply formatter and pipeline-style fixes.</td></tr>
<tr><td><code>funscript fmt</code></td><td>Format files, directories, or globs; check or print a diff.</td></tr>
<tr><td><code>funscript emit</code></td><td>Compile one FunScript file to TypeScript or TSX.</td></tr>
<tr><td><code>funscript build</code></td><td>Build TypeScript output or bundle a Bun executable.</td></tr>
<tr><td><code>funscript run</code></td><td>Bundle and run a program with its local FunScript imports.</td></tr>
<tr><td><code>funscript repl</code></td><td>Explore expressions in an interactive session.</td></tr>
<tr><td><code>funscript lsp --stdio</code></td><td>Start the Language Server Protocol server.</td></tr>
<tr><td><code>funscript explain</code></td><td>Show generated help for a language feature or operator.</td></tr>
<tr><td><code>funscript doc</code></td><td>Generate API docs from source and documentation comments.</td></tr>
<tr><td><code>funscript doctor</code></td><td>Check project prerequisites and FunScript configuration.</td></tr>
<tr><td><code>funscript test</code></td><td>Run FunScript and TypeScript tests using Vitest or Bun.</td></tr>
</tbody>
</table>

<pre>
<code class="language-bash">
funscript init my-app
funscript check src
funscript fmt src
funscript run src/main.fun
funscript build src/main.fun
</code>
</pre>

<p>See the <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/cli.md">CLI reference</a> for flags and command syntax. Use the project's package manager and development server for commands such as <code>dev</code> and <code>preview</code>.</p>
</details>

<details>
<summary>Editor, language server, and framework workflow</summary>

<p>The language server publishes diagnostics, hover information, definition/reference navigation, rename, inferred types, pipeline completions, and code actions for supported syntax. VS Code uses the bundled extension; other LSP clients can start <code>funscript lsp --stdio</code>.</p>

<p>The Vite plugin compiles FunScript modules in development and production builds. For tooling that consumes TypeScript directly, generate TypeScript views of selected sources. Bun and esbuild provide alternative build paths; tests can run under Vitest or Bun.</p>

<p>For example, a project can expose checks and build steps through package scripts:</p>

<pre>
<code class="language-json">
{
  "type": "module",
  "scripts": {
    "check": "funscript check src",
    "format": "funscript fmt src",
    "run": "funscript run src/main.fun",
    "build": "funscript build src/main.fun",
    "dev": "vite",
    "test": "vitest run"
  }
}
</code>
</pre>

<p>Configuration details are in the <a href="https://github.com/de-angelov/funscript/blob/main/docs/tooling.md">tooling guide</a> and <a href="https://github.com/de-angelov/funscript/tree/main/editors/vscode">VS Code extension documentation</a>.</p>
</details>

<details>
<summary>Runnable examples and generated references</summary>

<p>The repository includes examples for schemas, matching, services, HTTP forms, JSX, JavaScript interop, SQLite, pipelines, and concurrency. The project test suite compiles and type-checks them.</p>

<ul>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/greeter-service.fun">Services and layers</a></li>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/http-forms-cookies.fun">HTTP forms, cookies, and typed recovery</a></li>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/js-nullish.fun">JSNullish interop</a></li>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/order-fulfillment.fun">End-to-end order fulfillment</a></li>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/todo-dashboard.funx">JSX dashboard</a></li>
  <li><a href="https://github.com/de-angelov/funscript/blob/main/examples/sqlite-repository.fun">SQLite repository</a></li>
</ul>

<p>See the <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/language.md">language reference</a>, <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/cli.md">CLI reference</a>, and <a href="https://github.com/de-angelov/funscript/blob/main/docs/reference/examples.md">example inventory</a> for the full catalogs.</p>
</details>
