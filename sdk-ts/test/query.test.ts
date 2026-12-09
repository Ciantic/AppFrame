/**
 * Query typing tests, not exhaustive but covering key scenarios.
 *
 * This file does not work without ExampleBackend, first generate the TypeScript
 * SDK with:
 *
 * ```
 * lake exe example-backend-generator
 * ```
 */

import assert from "node:assert/strict";
import test from "node:test";
import { z } from "zod";
import { ApiClient, batch, transaction } from "../src/index.ts";
import {
  queryCustomer,
  queryInvoice,
  queryInvoiceRow,
  CreatedAtSchema,
  DeletedAtSchema,
  InsertHttpErrorSchema,
  InvoiceFieldSchema,
  InvoiceFilterSchema,
  InvoiceIdSchema,
  InvoiceInsertSchema,
  InvoiceProjectionSchema,
  MoneySchema,
  type CreatedAt,
  type DeletedAt,
  type InsertHttpError,
  type InvoiceField,
  type InvoiceFilter,
  type InvoiceId,
  type InvoiceInsert,
  type InvoiceProjection,
  type Money,
  type TenantId,
} from "../src/generated/index.ts";

type AssertExact<TActual, TExpected> =
  (<T>() => T extends TActual ? 1 : 2) extends (<T>() => T extends TExpected ? 1 : 2)
    ? true
    : never;

// Compile-time check that types.ts and schemas.ts agree bidirectionally.
const _schemaTypeChecks: [
  AssertExact<z.output<typeof InvoiceIdSchema>, InvoiceId>,
  AssertExact<z.output<typeof MoneySchema>, Money>,
  AssertExact<z.input<typeof MoneySchema>, string>,
  AssertExact<z.output<typeof CreatedAtSchema>, CreatedAt>,
  AssertExact<z.output<typeof DeletedAtSchema>, DeletedAt>,
  AssertExact<z.output<typeof InvoiceFieldSchema>, InvoiceField>,
  AssertExact<z.output<typeof InvoiceInsertSchema>, InvoiceInsert>,
  AssertExact<z.output<typeof InvoiceProjectionSchema>, InvoiceProjection>,
  AssertExact<z.output<typeof InvoiceFilterSchema>, InvoiceFilter>,
  AssertExact<z.output<typeof InsertHttpErrorSchema>, InsertHttpError>,
] = [true, true, true, true, true, true, true, true, true, true];
void _schemaTypeChecks;

// Compile-time type checks for query narrowing and excess property rejection.
export async function verifyQueryTypes(
  client: ApiClient,
  tenantId: TenantId,
  minAmount: Money,
  since: CreatedAt,
): Promise<void> {
  // 1. No query => all InvoiceFields, no includes.
  const allInvoices = await client.exec(queryInvoice());
  const first = allInvoices[0];
  if (first) {
    const _id: InvoiceId = first.id;
    const _num: string | null = first.number;
    const _total: Money = first.totalAmount;
    const _created: CreatedAt = first.createdAt;
    // @ts-expect-error customer is not included when include is omitted
    void first.customer;
    void [_id, _num, _total, _created];
  }

  // 2. Literal select narrows returned object keys.
  const projected = await client.exec(
    queryInvoice({
      select: ["id", "number"],
      filters: {
        tenantId,
        totalAmount__gte: minAmount,
        createdAt__gte: since,
      },
      orderBy: ["issueDate desc"],
      limit: 10,
    }),
  );
  const p = projected[0];
  if (p) {
    const _id: InvoiceId = p.id;
    const _num: string | null = p.number;
    // @ts-expect-error totalAmount was not selected
    void p.totalAmount;
    void [_id, _num];
  }

  // 3. Literal select + include narrows both root and nested relations.
  const withIncludes = await client.exec(
    queryInvoice({
      select: ["id"],
      include: {
        customer: { select: ["name"] },
        rows: { select: ["description", "totalAmount"], limit: 5 },
      },
    }),
  );
  const inc = withIncludes[0];
  if (inc) {
    const _id: InvoiceId = inc.id;
    const _custName: string | undefined = inc.customer?.name;
    const _rowAmt: Money | undefined = inc.rows[0]?.totalAmount;
    // @ts-expect-error email was not selected on customer
    void inc.customer?.email;
    // @ts-expect-error quantity was not selected on rows
    void inc.rows[0]?.quantity;
    void [_id, _custName, _rowAmt];
  }

  // 4. Customer query with nested invoices include.
  const customers = await client.exec(
    queryCustomer({
      select: ["id", "name"],
      include: {
        invoices: { select: ["number"] },
      },
    }),
  );
  if (customers[0]) {
    const _invNum: string | null | undefined = customers[0].invoices[0]?.number;
    void _invNum;
  }

  // 5. Leaf query (no relations) in batch and transaction.
  const [rows, tx] = await client.exec(
    batch([
      queryInvoiceRow({ select: ["id", "totalAmount"] }),
      transaction([queryInvoice({ select: ["id"] })]),
    ]),
  );
  void rows[0]?.totalAmount;
  void tx.results[0][0]?.id;

  // 6. Negative compile-time checks: mistyped keys, unknown fields, disallowed filter ops.
  // @ts-expect-error mistyped 'filter' instead of 'filters'
  void queryInvoice({ filter: { tenantId } });

  // @ts-expect-error unknown column in select
  void queryInvoice({ select: ["nonExistent"] });

  // @ts-expect-error notes does not allow eq (only iLike, contains, isNull)
  void queryInvoice({ filters: { notes: "hello" } });
}

test("queryInvoice encodes Zod v4 codecs into q=<JSON> and decodes projected response", async () => {
  const tenantId = "11111111-1111-4111-8111-111111111111" as TenantId;
  const invoiceId = "22222222-2222-4222-8222-222222222222" as InvoiceId;
  const since = new Date("2026-01-15T10:30:00.000Z") as CreatedAt;
  const minAmount = 1250n as Money;

  const op = queryInvoice({
    select: ["id", "number", "totalAmount", "createdAt"],
    include: {
      customer: { select: ["name"] },
      rows: { select: ["description", "totalAmount"] },
    },
    filters: {
      tenantId,
      totalAmount__gte: minAmount,
      createdAt__gte: since,
    },
    orderBy: ["issueDate desc"],
    limit: 5,
  });

  assert.ok(op.query && op.query.startsWith("q="), `expected q= query string, got: ${op.query}`);
  const decodedWire = JSON.parse(decodeURIComponent(op.query.slice(2))) as Record<string, unknown>;
  assert.deepEqual(decodedWire, {
    select: ["id", "number", "totalAmount", "createdAt"],
    include: {
      customer: { select: ["name"] },
      rows: { select: ["description", "totalAmount"] },
    },
    filters: {
      tenantId: "11111111-1111-4111-8111-111111111111",
      totalAmount__gte: "1250",
      createdAt__gte: "2026-01-15T10:30:00.000Z",
    },
    orderBy: ["issueDate desc"],
    limit: 5,
  });

  const wireResponse = [
    {
      id: invoiceId,
      number: "INV-001",
      totalAmount: "2500",
      createdAt: "2026-01-16T12:00:00.000Z",
      customer: { name: "Acme Oy" },
      rows: [{ description: "Consulting", totalAmount: "2500" }],
    },
  ];

  const parsed = z.decode(op.responseSchema, wireResponse);
  assert.equal(parsed.length, 1);
  assert.equal(parsed[0]!.id, invoiceId);
  assert.equal(parsed[0]!.number, "INV-001");
  assert.equal(parsed[0]!.totalAmount, 2500n);
  assert.ok(parsed[0]!.createdAt instanceof Date);
  assert.equal(parsed[0]!.createdAt.toISOString(), "2026-01-16T12:00:00.000Z");
  assert.deepEqual(parsed[0]!.customer, { name: "Acme Oy" });
  assert.deepEqual(parsed[0]!.rows, [{ description: "Consulting", totalAmount: 2500n }]);
});
