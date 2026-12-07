# Lean Application Framework

Humans, this readme is for you.

Goal is to allow to write business logic in Lean. 

Then let Rust handle the dirty parts like HTTP Server, interacting with
Postgres, or Redis, etc.

## Lean business logic layer

Idea is that you will build your application in Lean, but use libraries bound to
Rust packages.

Currently backend schema is built with macros in `AppFrame` and
`AppFrame.Postgres` deriving handlers.

## What it contains right now

- Ability to run small Axum HTTP Server as a Lean library. Way to  write your
  endpoint handlers code as Lean functions.

- Ability to interact with Postgres server with SQLx Lean library.

## Key aspects

- Backend has ability to generate TypeScript SDK, with type-safe errors.
- Backend can execute multiple endpoints in a single HTTP call.
- Backend can execute multiple transactional endpoints in a single HTTP call.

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