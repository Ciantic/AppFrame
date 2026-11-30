# Back-end application framework for Lean

Purpose of this application is to showcase the database driven backend
derivation with macros in Common, Postgres.

This is not an production app. Backwards-incompatible change should not try
preserve old behavior, and it should not reference outdated features in the
docs.

- `InvoicingService` is an example service that should be removable without breaking core functionality or tests.

- `UserService` is supposed to be more reusable, but it too is not used by other applications at the moment.