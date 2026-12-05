import { z } from "zod";
import type { ErrorPayload } from "./errors.ts";

export type HttpMethod = "GET" | "POST" | "PATCH" | "PUT" | "DELETE";

export type OperationOptions = {
  readonly id?: string;
};

/**
 * Pure descriptor of a single HTTP route call.
 *
 * `TBatchable` and `TTransactional` mirror `RouteMeta.batchable` and
 * `RouteMeta.transactional` in `AppFrame.HTTP` so invalid placements inside
 * `batch(...)` or `transaction(...)` fail at compile time.
 */
export type HttpOperation<
  TRes,
  TErr extends ErrorPayload = never,
  TBatchable extends boolean = boolean,
  TTransactional extends boolean = boolean,
> = {
  readonly kind: "request";
  readonly operationId: string;
  readonly method: HttpMethod;
  readonly path: string;
  readonly batchable: TBatchable;
  readonly transactional: TTransactional;
  readonly id?: string;
  readonly query?: string;
  readonly body?: unknown;
  readonly bodySchema?: z.core.$ZodType<any, unknown>;
  readonly responseSchema: z.core.$ZodType<TRes, unknown>;
  readonly errors: readonly z.core.$ZodType<TErr, unknown>[];
};

/**
 * An `HttpOperation` allowed inside `batch(...)`.
 */
export type BatchableHttpOperation<
  TRes = any,
  TErr extends ErrorPayload = any,
  TTransactional extends boolean = boolean,
> = HttpOperation<TRes, TErr, true, TTransactional>;

/**
 * An `HttpOperation` allowed inside `transaction(...)` (and therefore also `batch(...)`).
 */
export type TransactionalHttpOperation<
  TRes = any,
  TErr extends ErrorPayload = any,
> = HttpOperation<TRes, TErr, true, true>;

export type TransactionChild =
  | TransactionalHttpOperation<any, any>
  | TransactionOperation<readonly TransactionChild[]>;

export type BatchChild =
  | BatchableHttpOperation<any, any, boolean>
  | TransactionOperation<readonly TransactionChild[]>;

export type TransactionOptions = {
  readonly id?: string;
  readonly abortParentOnFailure?: boolean;
};

/**
 * Pure descriptor of a transactional block (root transaction or nested savepoint)
 * executed via `POST /api/batch`.
 */
export type TransactionOperation<TOps extends readonly TransactionChild[]> = {
  readonly kind: "transaction";
  readonly id?: string;
  readonly abortParentOnFailure?: boolean;
  readonly operations: TOps;
};

/**
 * Pure descriptor of a batch executed via `POST /api/batch`.
 */
export type BatchOperation<TOps extends readonly BatchChild[]> = {
  readonly kind: "batch";
  readonly operations: TOps;
};

export type AnyOperation =
  | HttpOperation<any, any, boolean, boolean>
  | TransactionOperation<readonly TransactionChild[]>
  | BatchOperation<readonly BatchChild[]>;

/**
 * Groups one or more batchable operations (requests and/or transactions) into a
 * single `POST /api/batch` call.
 *
 * Operations marked `@[http_not_batchable]` on the server (`batchable: false`)
 * are rejected at compile time.
 */
export function batch<const TOps extends readonly [BatchChild, ...BatchChild[]]>(
  operations: TOps,
): BatchOperation<TOps> {
  return { kind: "batch", operations };
}

/**
 * Groups one or more transactional operations (and/or nested savepoint
 * transactions) into a database transaction executed via `POST /api/batch`.
 *
 * Operations that are not transactional (`transactional: false`, e.g. routes
 * without `SQLx.TxNestable` or marked `@[http_not_transactional]`) and
 * non-batchable routes are rejected at compile time.
 */
export function transaction<const TOps extends readonly [TransactionChild, ...TransactionChild[]]>(
  operations: TOps,
  options?: TransactionOptions,
): TransactionOperation<TOps> {
  return {
    kind: "transaction",
    operations,
    ...(options?.id !== undefined ? { id: options.id } : {}),
    ...(options?.abortParentOnFailure !== undefined
      ? { abortParentOnFailure: options.abortParentOnFailure }
      : {}),
  };
}

/**
 * Encodes a typed query object into a URL query string without a leading `?`,
 * matching `AppFrame.HTTP.FromQuery` and `AppFrame.Batching.BatchEntry.query`.
 *
 * If `schema` is provided, runs `z.encode(schema, query)` first so Zod v4 codecs
 * (such as `bigint` or `Date`) are converted to wire values before serialization.
 */
export function encodeQueryParams(
  query: Readonly<Record<string, unknown>> | undefined,
  schema?: z.core.$ZodType<any, unknown>,
): string {
  if (query === undefined) {
    return "";
  }

  const encoded = (schema !== undefined ? z.encode(schema, query) : query) as Record<
    string,
    unknown
  >;
  const params = new URLSearchParams();

  for (const [key, value] of Object.entries(encoded)) {
    if (value === undefined || value === null) {
      continue;
    }

    if (Array.isArray(value)) {
      for (const item of value) {
        if (item !== undefined && item !== null) {
          params.append(key, String(item));
        }
      }
    } else {
      params.append(key, String(value));
    }
  }

  return params.toString();
}
