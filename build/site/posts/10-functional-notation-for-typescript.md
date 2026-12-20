---
title: "FunkScript: Reinventing Functional CoffeeScript"
tags: ["2026", "Programming"]
date: Oct 30, 2026
---

> **Update:** FunkScript now has a testable beta with full guides, API references, and an in-browser playground on the <a href="https://denisangelov.xyz/FunkScript/">FunkScript documentation site</a> (<a href="https://denisangelov.xyz/FunkScript/playground/">try the playground</a>).

<a href="https://coffeescript.org/"><strong>CoffeeScript</strong></a> made JavaScript lighter to write without replacing its runtime or ecosystem. FunkScript does the same for functional TypeScript.

TypeScript already has strong functional building blocks: <a href="https://effect.website/"><strong>Effect</strong></a> for typed effects, errors, and services; <a href="https://github.com/gvergnaud/ts-pattern"><strong>ts-pattern</strong></a> for exhaustive matching; and <a href="https://mutative.js.org/"><strong>Mutative</strong></a> for immutable updates. FunkScript composes them rather than replacing them. The friction is the syntax around them: repeated <code>yield*</code>, chained matches, and separate schema and type declarations.

FunkScript adds pipelines (<code>|&gt;</code> and <code>|&gt;&gt;</code>), <code>match</code>, <code>catch</code>, and schema declarations, then compiles to readable TypeScript. JavaScript interop and callback code rely on small helpers from the <code>funkscript</code> package. The goal is a notation that makes the typed, composable path the easiest one to write, not a replacement runtime or standard library.

<p><strong>Try FunkScript:</strong> The compiler is experimental and published on <a href="https://www.npmjs.com/package/funkscript">npm</a>. It requires Node 20 or newer. Scaffold a project with <code>npx</code>:</p>

<pre><code class="language-bash">npx funkscript init my-app
cd my-app
npm install
npm run run</code></pre>

<p>Local source modules can be imported directly with <code>.fun</code>, <code>.funx</code>, or <code>.ts</code> extensions. The compiler emits the corresponding JavaScript module specifiers. The older <code>funscript</code> command remains available as an alias.</p>

<p>Code snippets below omit imports; the linked examples are complete programs.</p>

<details>
<summary>At a glance: design and current status</summary>

<p><strong>Current limits:</strong> the language and tooling are experimental. Most runtime behavior comes from Effect and the JavaScript ecosystem; FunkScript is not a framework or test runner, and the VS Code extension is not yet on the Marketplace.</p>

<h3>Compiled output</h3>

<p>FunkScript emits ordinary TypeScript and TSX. A <code>match</code> becomes an exhaustive <code>ts-pattern</code> match:</p>

<pre>
<code class="language-js">
export area = (shape: Shape) =>
  match shape
    | Circle(radius) => Math.PI * radius * radius
    | Rectangle(width, height) => width * height
</code>
</pre>

<pre>
<code class="language-ts">
// imports omitted
export const area = (shape: Shape) => {
  return match(shape)
    .with({ _tag: "Circle" }, ({ radius }) => ((Math.PI * radius) * radius))
    .with({ _tag: "Rectangle" }, ({ width, height }) => (width * height))
    .exhaustive();
};
</code>
</pre>

<p><a href="https://github.com/de-angelov/FunkScript">Source repository</a> · <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md">Generated language reference</a> · <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/cli.md">Generated CLI reference</a></p>
</details>

<details>
<summary>Case study: the same login app in Effect and FunkScript</summary>

<p>Both repositories implement registration, login, session cookies, logout, and a PostgreSQL-backed protected page. After the Effect 4 migration they use the same <code>effect/http</code>, <code>effect/sql</code>, <code>effect/crypto</code>, and <code>Context.Service</code>/<code>Layer.effect</code> APIs. Running both against one database confirmed the parity: a session created by either app worked in the other, and a user registered by one could log in through the other. The remaining difference is notation.</p>

<h3>Registration flow</h3>

<p>The FunkScript handler sequences form decoding, registration, and session creation in an <code>effect</code> block. The shared <code>handleAuthErrors</code> function maps typed failures to HTTP responses:</p>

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
  const credentials = yield* readRegisterForm;
  const auth = yield* Auth;
  const session = yield* auth.register(credentials);
  return yield* withSession("/secret", session.token);
});

// Routes are layers, not a router value.
Layer.mergeAll(
  HttpRouter.add("POST", "/register", handleAppError(register())),
  // ...
);
</code>
</pre>

<p>In FunkScript, <code>catch</code> matches tagged failures and <code>|&gt;&gt; sync</code> lifts each response constructor into an Effect. In TypeScript, <code>Effect.catchTags</code> selects the same error tags and wraps each response in <code>Effect.sync</code>.</p>

<h3>Source size</h3>

<table>
<thead><tr><th>Module</th><th>FunkScript</th><th>TypeScript + Effect</th><th>FunkScript smaller by</th></tr></thead>
<tbody>
<tr><td>Domain schemas</td><td>35 lines</td><td>87 lines</td><td>60%</td></tr>
<tr><td>Errors</td><td>8 lines</td><td>45 lines</td><td>82%</td></tr>
<tr><td>Auth service</td><td>56 lines</td><td>126 lines</td><td>56%</td></tr>
<tr><td>Database</td><td>128 lines</td><td>197 lines</td><td>35%</td></tr>
<tr><td>HTTP handlers</td><td>125 lines</td><td>168 lines</td><td>26%</td></tr>
<tr><td>Password</td><td>48 lines</td><td>86 lines</td><td>44%</td></tr>
<tr><td>Main</td><td>17 lines</td><td>17 lines</td><td>0%</td></tr>
<tr><td>Pages</td><td>75 lines</td><td>146 lines</td><td>49%*</td></tr>
<tr><td>Config</td><td>0 lines</td><td>15 lines</td><td>100%</td></tr>
<tr><td><strong>All application source</strong></td><td><strong>492 lines (8 files)</strong></td><td><strong>887 lines (9 files)</strong></td><td><strong>45%</strong></td></tr>
</tbody>
</table>

<p>Counts use physical lines in <code>src/*.fun</code>/<code>src/*.funx</code> and <code>src/*.ts</code>/<code>src/*.tsx</code>, including blank lines and comments. Generated files and dependencies are excluded.</p>

<p>* The pages row includes the Effect version's 31-line inline stylesheet; FunkScript keeps 46 lines in <code>public/styles.css</code>. Excluding CSS, the pages are 75 vs 115 lines; including both stylesheets, 121 vs 146. The markup is nearly identical.</p>

<p>The savings are concentrated in schemas, errors, and service/effect-block declarations. <code>main</code> is a wash, JSX is close, and the <code>SqlSchema</code> queries have essentially the same shape. The raw total is 45%; adjusted for equivalent presentation and configuration it is roughly 36–42%: about 42–43% after excluding the Effect inline stylesheet, about 37% after counting FunkScript's external stylesheet, and about 36% after also excluding the Effect-only <code>config.ts</code>. The Effect version also keeps detailed validation messages and names operations with <code>Effect.fn</code>; those are behavior and instrumentation choices, not notation.</p>

<h3>Generated code and build cost</h3>

<p><code>funkscript build</code> emits 625 lines into <code>gen/</code>, which is gitignored. The output uses the same <code>Context.Service</code>, <code>Layer.effect</code>, <code>Schema.TaggedError</code>, <code>SqlSchema</code>, and <code>HttpRouter.add</code> patterns as the hand-written app. It also imports <code>ts-pattern</code> in four files and wraps each <code>effect</code> block in <code>Effect.scoped</code> — 15 occurrences for this app.</p>

<p>The developer maintains 492 lines instead of 887, at the cost of 625 generated lines that are not reviewed and three declared dependencies the Effect app does not have (<code>funkscript</code>, <code>ts-pattern</code>, and <code>mutative</code>). The Effect app is plain <code>tsc</code>.</p>

<p>The 492 lines are the application source, not the whole system. They sit on top of the FunkScript compiler and toolchain — a separate TypeScript project of about 54,000 source lines, including a lexer, parser, checker, code generator, formatter, LSP server, and CLI, with 17 runtime dependencies such as <code>esbuild</code>, <code>assemblyscript</code>, and <code>vscode-languageserver</code>. That machinery is a fixed cost shared across FunkScript projects rather than a per-app cost, but it is part of the adoption tradeoff; the table measures authored application source, not total system size. For reference, TypeScript 5.9.3 itself is about 278,000 lines of compiler and language-service source (about 443,000 for its whole <code>src/</code> tree), so 54,000 is a small-to-mid-size toolchain by comparison.</p>

<h3>Runtime differences</h3>

<p>Running both apps against one PostgreSQL database confirmed that sessions and password hashes are interchangeable. Only two observable differences remained. First, the Effect version reports the specific schema failure (<code>Username must be at least 3 characters.</code>), while FunkScript returns <code>Invalid form submission.</code> Second, the Effect version inlines its CSS, while FunkScript serves <code>/styles.css</code> from <code>public/styles.css</code> (<code>200</code> on FunkScript, <code>404</code> on Effect). Everything else — routes, cookies, token format, password hashing, redirects, and status codes — matched.</p>

<p>Compare the source directly: <a href="https://github.com/de-angelov/funscript-user-login/blob/main/src/http.fun">FunkScript HTTP handlers</a>, <a href="https://github.com/de-angelov/funscript-user-login/blob/main/src/auth.fun">FunkScript auth service</a>, <a href="https://github.com/de-angelov/effect-user-login/blob/main/src/http.ts">TypeScript HTTP handlers</a>, and <a href="https://github.com/de-angelov/effect-user-login/blob/main/src/auth.ts">TypeScript auth service</a>.</p>
</details>

<details>
<summary>Language quick reference: bindings, functions, records, and pipelines</summary>

<p>The examples cover bindings, functions, records, arrays, and pipelines.</p>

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

<p>Bindings are immutable. Functions use arrow syntax. A block whose body is a single expression returns that expression; multi-statement bodies require an explicit <code>=&gt; value</code> return. Records are immutable by default. In a pipeline, a bare stage such as <code>filter</code> or <code>map</code> resolves to the companion function for the input type when the match is unambiguous.</p>

<p>See the full <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/syntax.md">syntax guide</a> and <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md">generated language reference</a>.</p>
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

<p>Schemas do not validate until you decode. Decode untrusted input at the boundary before treating it as domain data. Tagged unions are exhaustively matched, and refinements enforce constraints such as string length or numeric range.</p>

<p>Reference: <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#schema">schema</a>, <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#schemainput">SchemaInput</a>, and <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/examples.md">schema examples</a>.</p>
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

<ul>
  <li><code>Success(value)</code> matches a non-nullish value.</li>
  <li><code>Failure(Null)</code> matches <code>null</code>.</li>
  <li><code>Failure(Undefined)</code> matches <code>undefined</code>.</li>
</ul>

<p>These are compiler patterns, not an Effect <code>Result</code>; the runtime value remains <code>T | null | undefined</code>. The type alias does not validate input. To pass a literal <code>null</code> or <code>undefined</code> to a JavaScript API, write it explicitly in <code>ts { ... }</code>.</p>

<p>Example: <a href="https://github.com/de-angelov/FunkScript/blob/main/examples/js-nullish.fun">JS nullish matching</a>. See also <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/optional-arguments.md">optional arguments and JS interop</a>.</p>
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

<p><code>catch</code> handles selected tagged failures; unmatched failures propagate. Each branch must return an Effect. It handles the typed failure channel, not defects or fiber interruption.</p>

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

<p>Examples: <a href="https://github.com/de-angelov/FunkScript/blob/main/examples/greeter-service.fun">services and layers</a> and <a href="https://github.com/de-angelov/FunkScript/blob/main/examples/http-forms-cookies.fun">HTTP forms, validation, cookies, and recovery</a>. Reference: <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#catch">catch</a>.</p>
</details>

<details>
<summary>Pipelines and deferred pipelines: <code>|&gt;</code> and <code>|&gt;&gt;</code></summary>

<p><code>|&gt;</code> feeds its left operand into the right-hand function: <code>value |&gt; f</code> calls <code>f(value)</code>, and <code>value |&gt; f(a)</code> calls the curried <code>f(a)(value)</code>. <code>|&gt;&gt;</code> wraps the left operand in a zero-argument thunk and passes that thunk to the right-hand function.</p>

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

<p><code>|&gt;&gt;</code> wraps the complete pipeline to its left, so evaluation is deferred until the receiving function invokes the thunk. Use it when an API expects a thunk, such as <code>Effect.sync</code> or a lazy callback. It replaces an explicit <code>() =&gt; expression</code> at that call site; it does not compose two functions into a new function.</p>

<p>Reference: <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md">language operators</a>. Example: <a href="https://github.com/de-angelov/FunkScript/blob/main/examples/pipeline-helpers.fun">pipeline helpers</a>.</p>
</details>

<details>
<summary>Immutable updates and structured concurrency</summary>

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

<p><code>par</code> runs a group of effects concurrently and returns their results. For collections, use <code>Effect.forEach</code> or <code>Effect.all</code> with an explicit concurrency limit when work should be bounded.</p>

<pre>
<code class="language-js">
export fetchDashboard = (userId: String) =>
  par {
    user <- fetchUser(userId)
    orders <- fetchOrders(userId)
  }
</code>
</pre>

<p>For long-running workers, fork a fiber into a scope so it is interrupted and its finalizers run when the scope closes:</p>

<pre>
<code class="language-js">
export pipeline =
  effect {
    jobs <- Queue.bounded<Job>(100)
    _ <- Effect.forkScoped(producer(jobs))
    _ <- Effect.forkScoped(worker(jobs))
    Effect.Never
  }
  |> Effect.scoped
</code>
</pre>

<p><code>Effect.forkDetach</code> creates a fiber that nobody owns; it keeps running after its caller is interrupted. Use it only in <code>entry</code> modules for genuine background daemons, and prefer <code>forkScoped</code> or <code>Layer.effectDiscard(Effect.forkScoped(...))</code> otherwise. <code>Effect.forkChild</code> ties a fiber to its parent fiber as a middle option.</p>

<p>Reference: <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#mut">mut</a> and <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#par">par</a>.</p>
</details>

<details>
<summary>JavaScript, TypeScript, JSX, and package interop</summary>

<p>Use <code>js</code> in an effect block for Promise-returning or throwing JavaScript APIs. Thrown exceptions and rejected Promises become <code>JsInteropError</code> failures. Nullable or optional results are converted to <code>Option</code> by default; use <code>JSNullish</code> when callers must distinguish null from undefined.</p>

<p>Use <code>ts { ... }</code> to embed TypeScript syntax without a FunkScript equivalent. Author JSX components in <code>.funx</code>; the generated TSX is checked against the project's TypeScript and React declarations.</p>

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

<p>Reference: <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#js">js</a>, <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#ts">ts</a>, <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md#jsnullish">JSNullish</a>, and the <a href="https://github.com/de-angelov/FunkScript/tree/main/editors/vscode">VS Code extension</a>.</p>
</details>

<details>
<summary>CLI and day-to-day tooling</summary>

<table>
<thead><tr><th>Command</th><th>Use</th></tr></thead>
<tbody>
<tr><td><code>funkscript init</code></td><td>Scaffold a project from a template.</td></tr>
<tr><td><code>funkscript check</code></td><td>Type-check source and optionally apply formatter and pipeline-style fixes.</td></tr>
<tr><td><code>funkscript fmt</code></td><td>Format files, directories, or globs; check or print a diff.</td></tr>
<tr><td><code>funkscript emit</code></td><td>Compile one FunkScript file to TypeScript or TSX.</td></tr>
<tr><td><code>funkscript build</code></td><td>Build TypeScript output or bundle a Bun executable.</td></tr>
<tr><td><code>funkscript run</code></td><td>Bundle and run a program with its local FunkScript imports.</td></tr>
<tr><td><code>funkscript repl</code></td><td>Explore expressions in an interactive session.</td></tr>
<tr><td><code>funkscript lsp --stdio</code></td><td>Start the Language Server Protocol server.</td></tr>
<tr><td><code>funkscript explain</code></td><td>Show generated help for a language feature or operator.</td></tr>
<tr><td><code>funkscript doc</code></td><td>Generate API docs from source and documentation comments.</td></tr>
<tr><td><code>funkscript doctor</code></td><td>Check project prerequisites and FunkScript configuration.</td></tr>
<tr><td><code>funkscript test</code></td><td>Run FunkScript and TypeScript tests using Vitest or Bun.</td></tr>
</tbody>
</table>

<p>See the <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/cli.md">CLI reference</a> for flags and command syntax. FunkScript does not wrap the Vite dev server, package management, or the test runner; use those directly.</p>
</details>

<details>
<summary>Editor, language server, and framework workflow</summary>

<p>The language server provides diagnostics, hover, go-to-definition/references, rename, inferred types, pipeline completions, and code actions. The VS Code extension uses the installed <code>funkscript</code> executable; its Marketplace release is in progress. Other LSP clients can run <code>funkscript lsp --stdio</code>.</p>

<p>The Vite plugin compiles <code>.fun</code>/<code>.funx</code> in development and production. For tools outside Vite, generate a TypeScript view of the source; Bun and esbuild are alternative build paths.</p>

<p>For example, a project can expose checks and build steps through package scripts:</p>

<pre>
<code class="language-json">
{
  "type": "module",
  "scripts": {
    "check": "funkscript check src",
    "format": "funkscript fmt src",
    "run": "funkscript run src/main.fun",
    "build": "funkscript build src/main.fun",
    "dev": "vite",
    "test": "vitest run"
  }
}
</code>
</pre>

<p>Configuration details are in the <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/tooling.md">tooling guide</a> and <a href="https://github.com/de-angelov/FunkScript/tree/main/editors/vscode">VS Code extension documentation</a>.</p>
</details>

<details>
<summary>Pit of success: guardrails and escape hatches</summary>

<p>FunkScript's design goal is that the well-typed, composable path is the natural one to write. The language and toolchain enforce fifteen guarantees, each removing a common failure mode. Every guardrail has an explicit escape hatch.</p>

<h3>The fifteen guarantees</h3>

<table>
<thead><tr><th>#</th><th>Guarantee</th><th>Mechanism</th></tr></thead>
<tbody>
<tr><td>1.1</td><td>Cannot forget a case</td><td><code>match</code> without <code>_</code> compiles to ts-pattern <code>.exhaustive()</code></td></tr>
<tr><td>1.2</td><td>Cannot hide an effect</td><td>Non-final bare expressions are syntax errors; nested-effect warning</td></tr>
<tr><td>1.3</td><td>Cannot hide a dependency</td><td>Services tracked in Effect's <code>R</code> channel; missing layers are type errors</td></tr>
<tr><td>1.4</td><td>Cannot throw an untyped error</td><td>No <code>throw</code>/<code>try</code>/<code>catch</code>; failures are <code>error</code> declarations in <code>E</code></td></tr>
<tr><td>1.5</td><td>Cannot mutate by accident</td><td>Immutable by default; <code>{ ...x, a.b: 1 }</code> and <code>mut</code> for copy-on-write; <code>Effect.Ref</code> for shared state</td></tr>
<tr><td>1.6</td><td>Cannot lose types or let schemas drift</td><td>Data <code>schema</code> emits both <code>Schema</code> and TS <code>type</code>; explicit <code>any</code> is a compile error</td></tr>
<tr><td>1.7</td><td>Cannot get stuck in the output</td><td>Readable, source-mapped TypeScript; <code>funkscript emit</code> is first-class; no runtime</td></tr>
<tr><td>1.8</td><td>Cannot bikeshed the basics</td><td>One default for Vite, Vitest, <code>tsc</code>, formatter, scaffold</td></tr>
<tr><td>1.9</td><td>Cannot hide time or randomness</td><td><code>Date.now()</code>, <code>Math.random()</code> rejected; use <code>Clock</code>/<code>DateTime</code>/<code>Random</code> + <code>TestClock</code></td></tr>
<tr><td>1.10</td><td>Cannot run an effect mid-program</td><td><code>Effect.run*</code> only in <code>entry</code> modules; <code>export main</code> + <code>runMain</code> at the edge</td></tr>
<tr><td>1.11</td><td>Cannot read config from globals</td><td><code>process.env</code> rejected; typed <code>Config</code> + <code>Schema</code> + <code>Redacted</code></td></tr>
<tr><td>1.12</td><td>Cannot cast past a schema</td><td>No <code>as</code> keyword; schema constructors with compile-time literal validation</td></tr>
<tr><td>1.13</td><td>Cannot leak a goroutine</td><td>Structured concurrency: <code>Effect.forEach</code>/<code>all</code> with <code>concurrency</code>, <code>forkScoped</code>; <code>forkDetach</code> flagged</td></tr>
<tr><td>1.14</td><td>Cannot write silent comparison bugs</td><td><code>&lt;</code>, <code>&gt;</code> only for proven numbers; dates/decimals use explicit <code>Order</code></td></tr>
<tr><td>1.15</td><td>Cannot use fragile JS primitives</td><td><code>Int</code>, <code>Float</code>, <code>Decimal</code>, <code>DateTimeUtc</code>, immutable collections as defaults</td></tr>
</tbody>
</table>

<h3>Tooling is part of the pit</h3>

<ul>
  <li><code>funkscript check</code> is the gate — parse, resolve, type-check, project checks.</li>
  <li><code>funkscript fmt</code> is the only formatter — no config drift.</li>
  <li><code>funkscript test</code> runs Vitest, discovers <code>*.test.fun</code>.</li>
  <li><code>funkscript build</code> fails if <code>funkscript check</code> fails.</li>
  <li>The editor (LSP) provides diagnostics, hover, go-to-definition, rename, pipeline completions.</li>
</ul>

<h3>Where the guardrails stop</h3>

<p>Every guarantee has an escape hatch: raw TypeScript via <code>ts { ... }</code>, <code>Effect.die</code>/<code>orDie</code> for defects, custom <code>ConfigProvider</code>, <code>Effect.forkDetach</code> in <code>entry</code> modules, and <code>Effect.Ref</code>/<code>Queue</code> for shared state. The philosophy: <em>a pit of success is not a prison.</em></p>

<p>See the full <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/pit-of-success.md">pit of success document</a> for failure modes, review questions for new features, and the Go analogy.</p>
</details>

<details>
<summary>Runnable examples and generated references</summary>

<p>Every example below is compiled and type-checked in CI. A good reading order:</p>

<ul>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/hello.fun">hello.fun</a> — bindings, functions, and a first effect.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/shapes.fun">shapes.fun</a> — schemas and exhaustive matching.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/greeter-service.fun">greeter-service.fun</a> — services and layers.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/pipeline-helpers.fun">pipeline-helpers.fun</a> — pipelines and deferred stages.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/js-nullish.fun">js-nullish.fun</a> — JavaScript null and undefined interop.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/http-forms-cookies.fun">http-forms-cookies.fun</a> — HTTP forms, cookies, and typed recovery.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/todo-dashboard.funx">todo-dashboard.funx</a> — JSX components.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/order-fulfillment.fun">order-fulfillment.fun</a> — an end-to-end program.</li>
  <li><a href="https://github.com/de-angelov/FunkScript/blob/main/examples/sqlite-repository.fun">sqlite-repository.fun</a> — a SQLite-backed repository.</li>
</ul>

<p>See the <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/language.md">language reference</a>, <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/cli.md">CLI reference</a>, and <a href="https://github.com/de-angelov/FunkScript/blob/main/docs/reference/examples.md">example inventory</a> for the full catalogs.</p>
</details>
