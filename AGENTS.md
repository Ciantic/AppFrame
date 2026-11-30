# Back-end application framework for Lean

Purpose of this application is to provide Application Framework for building backend database heavy applications in Lean.

This is not in production. Backwards-incompatible change should not try
preserve old behavior, and it should not reference outdated features in the
docs.

- `InvoicingService` is an example service that should be removable without breaking core functionality or tests.

- `UserService` is supposed to be more reusable, but it too is not used by other applications at the moment.