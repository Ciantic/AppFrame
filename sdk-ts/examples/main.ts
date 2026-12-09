/**
 * Example usage of the AppFrame TypeScript SDK.
 *
 * This file does not work without ExampleBackend, first generate the TypeScript
 * SDK with:
 *
 * ```
 * lake exe example-backend-generator
 * ```
 */

import { ApiClient, ApiError, batch, transaction } from "../src/index.ts";
import {
  InvoiceIdSchema,
  MoneySchema,
  TenantIdSchema,
  queryCustomer,
  health,
  queryInvoice,
  queryInvoiceRow,
  sendInvoices,
} from "../src/generated/index.ts";

const baseUrl = process.env["APPFRAME_URL"] ?? "http://127.0.0.1:3000";

/**
 * The example backend authenticates with the development `x-user` header
 * (`devHeaderAuthenticator` in ExampleBackend/Main.lean).
 */
function clientFor(user: string = "alice"): ApiClient {
  return new ApiClient({ baseUrl, headers: { "x-user": user } });
}

const alice = clientFor();

/** Deterministic ids seeded by ExampleBackend/Mockdata.lean. */
const tenantId = TenantIdSchema.parse("01950000-0000-7000-8000-000000000001");
const firstInvoiceId = InvoiceIdSchema.parse("01950000-0000-7000-8000-000000000101");
const invoiceIds = [
  firstInvoiceId,
  InvoiceIdSchema.parse("01950000-0000-7000-8000-000000000102"),
  InvoiceIdSchema.parse("01950000-0000-7000-8000-000000000103"),
];

function pretty(value: unknown): string {
  return JSON.stringify(value, (_key, item) => (typeof item === "bigint" ? item.toString() : item), 2);
}

// 1. Health check. `@[http_not_batchable]` keeps it out of `batch(...)`.
console.log(`GET ${baseUrl}/health ->`, await alice.exec(health()));

// 2. Nested includes. `select` narrows the response type at compile time, and
//    `include` embeds related rows decoded with their own schemas.
const invoices = await alice.exec(
  queryInvoice({
    select: ["id", "number", "totalAmount"],
    include: {
      customer: { select: ["id", "name", "email"] },
      rows: { select: ["description", "quantity", "totalAmount"], orderBy: ["totalAmount desc"] },
    },
    filters: {
      tenantId,
      // `Money` is a Zod codec: the filter object takes bigints, the wire takes strings.
      totalAmount__gte: MoneySchema.parse("300"),
    },
    orderBy: ["totalAmount desc"],
  }),
);

console.log(`\n${invoices.length} invoice(s) with totalAmount >= 300:`);
for (const invoice of invoices) {
  console.log(`${invoice.number} (${invoice.totalAmount}) — customer: ${invoice.customer?.name ?? "(none)"}`);
  for (const row of invoice.rows ?? []) {
    console.log(`  ${row.description ?? "(no description)"} x${row.quantity ?? 0} = ${row.totalAmount}`);
  }
}
console.log(pretty(invoices));

// 3. Reverse include: customers with their invoices.
const customers = await alice.exec(
  queryCustomer({
    select: ["id", "name"],
    include: { invoices: { select: ["number", "totalAmount"], orderBy: ["totalAmount desc"] } },
    filters: { name__iLike: "%widgets%" },
  }),
);
console.log("\nCustomers with their invoices:");
console.log(pretty(customers));

// 4. Batch: three independent queries in one POST /api/batch round trip.
const [batchInvoices, batchCustomers, batchRows] = await alice.exec(
  batch([
    queryInvoice({ select: ["id", "number", "totalAmount"] }),
    queryCustomer({ select: ["id", "name"] }),
    queryInvoiceRow({
      select: ["id", "description", "totalAmount"],
      filters: { invoiceId__any: invoiceIds },
      orderBy: ["totalAmount desc"],
      limit: 3,
    }),
  ]),
);
console.log(
  `\nbatch -> ${batchInvoices.length} invoices, ${batchCustomers.length} customers, ${batchRows.length} invoice rows`,
);

// 5. Transaction: `sendInvoices` is transactional on the server, and the read
//    below runs inside the same database transaction.
const sent = await alice.exec(
  transaction([
    sendInvoices(invoiceIds),
    queryInvoiceRow({
      select: ["description", "totalAmount"],
      filters: { invoiceId: firstInvoiceId },
      orderBy: ["totalAmount desc"],
    }),
  ]),
);
console.log(`transaction committed: ${sent.committed}`);
console.log("sendInvoices ->", pretty(sent.results[0]));
console.log("invoice rows ->", pretty(sent.results[1]));

// 6. Errors: `safeExec` returns a typed result instead of throwing; `exec`
//    throws the same `ApiError`, narrowable by `code`.
const anonymous = new ApiClient({ baseUrl });
const unauthenticated = await anonymous.safeExec(queryInvoice({ select: ["id"] }));
if (!unauthenticated.ok && unauthenticated.error instanceof ApiError) {
  console.log(
    `\nanonymous -> HTTP ${unauthenticated.status} ${unauthenticated.error.code}: ${unauthenticated.error.message}`,
  );
}

const forbidden = await clientFor("bob").safeExec(queryInvoice({ select: ["id"] }));
if (!forbidden.ok && forbidden.error instanceof ApiError) {
  console.log(`bob -> HTTP ${forbidden.status} ${forbidden.error.code}: ${forbidden.error.message}`);
}

try {
  await anonymous.exec(queryInvoice());
} catch (error) {
  if (error instanceof ApiError) {
    console.log(`exec threw ${error.code} (HTTP ${error.status}): ${error.message}`);
  } else {
    throw error;
  }
}
