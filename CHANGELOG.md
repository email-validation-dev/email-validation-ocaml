# Changelog

All notable changes to the OCaml SDK. The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/)
and the version follows [Semantic Versioning](https://semver.org/).

## [1.0.3] - 2026-12-31

### Security

- Security fixes. Please update to 1.0.3.

## [1.0.2] - 2026-12-30

### Changed

- The README's first bulk example waits for the job, saves the results and stops with an error when the job did not
  complete. It also shows how dune builds the release beside your program. Only the version number changes in the
  code.

## [1.0.1] - 2026-12-30

### Changed

- The README says where the SDK runs: macOS and Linux; on Windows, use WSL. Only the version number changes in the code.

## [1.0.0]

### Added

- `Bulk.create` sends an `Idempotency-Key`, the same on every attempt of one call, so a list sent again after a lost
  answer makes one job and is charged once. It is retried after a network failure or a timeout, and after a `409` with
  `Retry-After` (the first upload is still being stored). `idempotency_key` sets your own key, for a program that may
  run twice.
- The first version: validate, credits, usage, status, bulk jobs and webhook verification and signing, with the
  API's vocabulary and `eu_base_url`. Bulk jobs are created from a list, text, bytes, a file path or a channel; get,
  start, cancel and wait work on them, and results come whole, as a stream, by range or as a download with resume.
- A built-in transport that runs the curl tool once per attempt (redirects never followed, no connection reused,
  the key and the body handed over through pipes), its own JSON reader and writer, and its own SHA-256 /
  HMAC-SHA256 for webhook signatures: the compiler's own libraries only.
