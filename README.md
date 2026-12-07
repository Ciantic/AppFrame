# Lean Application Framework

Humans, this readme is for you.

Goal is to allow to write business logic in Lean. 

Then let Rust handle the dirty parts like HTTP Server, interacting with
Postgres, or Redis, etc.

## Key aspects

Not all of these work as I would yet like, but they exist at some form:

- Lean functions can be marked with attributes, to make them routes.
- UserService that has minimal login mechanims and tenancy.
- Permission system that supports tenancy.
- Input and output types don't need to reference HTTP types, they need to be
  serializable.
    - One tertiary goal is that most endpoints could be executed in future with
      e.g. GRPC or other ways rather than HTTP.
- Dependency injection mechanims from AppState and via middlewares to the Lean
  defined functions.
- Can execute multiple endpoints in a single HTTP call.
- Can execute multiple transactional endpoints in a single HTTP call.
- Has ability to generate TypeScript SDK, with type-safe errors.

## Transactional batching

This is a feature that I see lacking in many backend systems, but in my opinion
is extremely handy in practice.

Suppose you are viewing an invoice that has invoice rows. These are usually in
different tables at the backend. In other systems updating invoice and rows are
done with one own endpoint, which bloats up the endpoints when you have more
logic.

Instead in this system you can create a client-side transactional batch, in
pseudo code:

```typescript
const batch = transaction([insertInvoice(...), insertInvoiceRows(...)]) -> Operation<...>
client.exec(batch) -> Promise<...>
```
This ensures that invoice and its rows are done in one database transaction.

## Background

I have multiple attempts at this, you can find my .NET / Rust and TypeScript
attempts from other repositories. I also had earlier Lean implementation, but
was inspired to try again.