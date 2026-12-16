module

public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame
open AppFrame.Repository.Queryable

namespace InvoicingService

/-- Read-only aggregated invoice totals per `(tenantId, customerId)` backed by an inline SQL subquery. -/
@[db_write_guard (tenantId),
  db_order (invoiceCount, totalAmount, tiebreaker := [tenantId, customerId]),
  db_query_ops tenantId (eq, any),
  db_query_ops customerId (eq, any),
  db_query_ops invoiceCount (eq, gt, gte, lt, lte),
  db_query_ops netAmount (eq, gt, gte, lt, lte, between),
  db_query_ops taxAmount (eq, gt, gte, lt, lte, between),
  db_query_ops totalAmount (eq, gt, gte, lt, lte, between),
  db_query_permission invoice:query and customer:query,
  db_subquery r#"
    SELECT
      i."tenantId",
      i."customerId",
      COUNT(*) AS "invoiceCount",
      COALESCE(SUM(i."netAmount"), 0)::BIGINT AS "netAmount",
      COALESCE(SUM(i."taxAmount"), 0)::BIGINT AS "taxAmount",
      COALESCE(SUM(i."totalAmount"), 0)::BIGINT AS "totalAmount"
    FROM "invoices" i
    WHERE i."deletedAt" IS NULL
      AND i."customerId" IS NOT NULL
    GROUP BY i."tenantId", i."customerId"
  "#]
public structure CustomerInvoiceSummary where
  tenantId : UserService.TenantId
  customerId : CustomerId
  invoiceCount : Int64 := 0
  netAmount : Money := { amount := 0 }
  taxAmount : Money := { amount := 0 }
  totalAmount : Money := { amount := 0 }
  deriving AppFrame.Payload, DbQueryable

@[db_relation, expose]
public def CustomerInvoiceSummary.customerRel : Relations.Relation CustomerInvoiceSummary Customer :=
  { name := "customer", cardinality := .one, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("customerId", "id")] }

@[db_relation, expose]
public def Customer.invoiceSummaryRel : Relations.Relation Customer CustomerInvoiceSummary :=
  { name := "invoiceSummary", cardinality := .optionalOne, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("id", "customerId")] }

end InvoicingService
