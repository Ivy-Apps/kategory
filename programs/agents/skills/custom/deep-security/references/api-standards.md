# HTTP and API standards - the regressions card

Read when the diff touches HTTP or API code: a route, a handler, a client, a
schema or an OpenAPI file. Each item says what breaks, how to spot it and the
fix. A finding names the standard and the fix. When code outside the repo
calls the API, use the Published Exposure word from your bar.

Contents: HTTP semantics; Errors; URIs; JSON; OpenAPI changes; Deprecation;
Pagination; Caching; Sources.

## HTTP semantics (RFC 9110)

- **Unsafe GET.** A GET or HEAD handler writes state. Breaks: crawlers,
  prefetch and retries change data. Spot: a write inside a GET route. Fix:
  move the write to POST, PUT, PATCH or DELETE (RFC 9110 §9.2.1).
- **Non-idempotent PUT or DELETE.** A second identical PUT or DELETE has a
  different effect, such as an appended row or a 500 on a missing item.
  Breaks: client and proxy retries. Fix: make the repeat a no-op that
  succeeds (§9.2.2).
- **POST retries.** A POST that creates a payment or an order has no retry
  key. Breaks: a timeout retry charges twice. Fix: accept an
  `Idempotency-Key` header. It is an IETF draft, not an RFC: cite RFC 9110
  §9.2.2 as the rule.
- **Wrong status code.** An error sent as 200 with an error body, 500 for bad
  input, or a changed code on an existing route. Breaks: clients that branch
  on the code. Fix: 4xx for client faults, 5xx for server faults, and keep
  existing codes stable (§15).

## Errors (RFC 9457)

- **Ad hoc error bodies.** A new error shape differs per route. Breaks:
  clients parse each one by hand. Fix: `application/problem+json` with
  `type`, `title`, `status` and `detail`. RFC 9457 replaces RFC 7807 with the
  same format: a diff citing 7807 is not a finding on its own.
- **Changed error shape.** An existing error body loses or renames a field.
  Breaks: clients that read it. Fix: treat it as a breaking change (see
  OpenAPI changes).

## URIs (RFC 3986)

- **Unencoded input in a URL.** A path segment or query value is built by
  string concatenation. Breaks: a `/`, `?`, `#` or space in the value
  changes the target. Spot: a template or `+` building a URL. Fix:
  percent-encode each component (RFC 3986 §2.1, §3) with the platform's URL
  builder.
- **Renamed or moved path.** An existing route changes path. Breaks: every
  caller and bookmark. Fix: keep the old path, or redirect and deprecate it.

## JSON (RFC 8259)

- **64-bit ids as numbers.** An `int64`, `long` or `bigint` id is written as
  a JSON number. Breaks: JavaScript clients round integers beyond
  2^53 - 1, so the id points at another row. Spot: a 64-bit field serialized
  as a number. Fix: send it as a string (RFC 8259 §6, RFC 7493 §2.2).
- **Null versus absent.** A field that was absent is now `null`, or the
  reverse. Breaks: clients that test one of the two. Fix: keep the existing
  form, and document it in the schema.
- **Money as floats.** A price or amount as a binary float. Breaks: rounding.
  Fix: integer minor units or a decimal string.

## OpenAPI changes

These are de facto rules: OpenAPI itself defines no compatibility rules.
Each one breaks existing clients. Fix: a MAJOR version bump (semver 2.0.0
item 8) or a new versioned route.

- **Added required request field.** Old clients do not send it.
- **Removed or renamed response field.** Old clients read it.
- **Changed type.** A string becomes a number, an object becomes an array.
- **Narrowed request enum.** A value old clients send is now refused.
- **Widened response enum.** Strict clients fail on the new value.
- **Nullable in 3.1.** An OpenAPI 3.1 document uses `nullable: true`. It is
  ignored there, so a nullable field is declared non-null. Fix:
  `type: [T, "null"]` (JSON Schema 2020-12).

Spot: a diff in an `openapi.yaml`, a schema type, a DTO or a serializer.

## Deprecation (RFC 9745, RFC 8594)

- **Removal without notice.** A field or route is removed in one step.
  Breaks: callers learn at the failure. Fix: announce it first with the
  `Deprecation` header (RFC 9745) and a `Sunset` date (RFC 8594), then
  remove it in a MAJOR release.

## Pagination (RFC 8288)

- **Changed page shape.** A list switches from offset to cursor, changes its
  default page size or drops its next link. Breaks: clients that walk pages.
  Fix: keep the old shape, or version it. Send next and previous pages as a
  `Link` header with `rel="next"` (RFC 8288). Cursor or offset is a design
  choice, not a standard.
- **Unbounded list.** A new list route has no page limit. Breaks: the
  response grows with the table. Fix: a default and a maximum page size.

## Caching (RFC 9111)

- **Cached private data.** A per-user response has no `Cache-Control:
  private` or `no-store`. Breaks: a shared cache serves one user's data to
  another. Fix: set the header on every per-user response.
- **Missing `Vary`.** The response depends on a request header, such as
  `Accept-Language` or `Authorization`, without `Vary` naming it. Breaks:
  caches serve the wrong variant. Fix: list each such header in `Vary`.

## Sources

- RFC 9110 HTTP Semantics: https://www.rfc-editor.org/rfc/rfc9110
- RFC 9111 HTTP Caching: https://www.rfc-editor.org/rfc/rfc9111
- RFC 9457 Problem Details: https://www.rfc-editor.org/rfc/rfc9457
- RFC 3986 URI syntax: https://www.rfc-editor.org/rfc/rfc3986
- RFC 8259 JSON and RFC 7493 I-JSON: https://www.rfc-editor.org/rfc/rfc8259,
  https://www.rfc-editor.org/rfc/rfc7493
- RFC 8288 Web Linking: https://www.rfc-editor.org/rfc/rfc8288
- RFC 9745 Deprecation and RFC 8594 Sunset:
  https://www.rfc-editor.org/rfc/rfc9745, https://www.rfc-editor.org/rfc/rfc8594
- Idempotency-Key, IETF draft:
  https://datatracker.ietf.org/doc/draft-ietf-httpapi-idempotency-key-header/
- OpenAPI 3.1.0: https://spec.openapis.org/oas/v3.1.0.html
- Semantic Versioning 2.0.0: https://semver.org/spec/v2.0.0.html
