module

public import Std.Time
public import AppFrame.Common
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Seller
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame

namespace InvoicingService

public structure InvoiceSentId where
  value : Common.Uuid
  deriving Common.Primitive

public structure InvoiceSent where
  id : InvoiceSentId
  tenantId : UserService.TenantId
  invoiceId : InvoiceId
  sentAt : Std.Time.Timestamp
  number : String
  customerId : Option CustomerId := none
  customerName : String
  customerEmail : Common.EmailAddress
  customerAddress : String
  customerBusinessId : String
  customerEInvoiceAddress : Option String := none
  customerEInvoiceOperator : Option String := none
  sellerId : Option SellerId := none
  sellerName : String
  sellerBusinessId : String
  sellerEInvoiceAddress : Option String := none
  sellerEInvoiceOperator : Option String := none
  language : Common.LanguageCode
  issueDate : Std.Time.Timestamp
  dueDate : Std.Time.Timestamp
  notes : String
  netAmount : Money
  taxAmount : Money
  totalAmount : Money
  deriving Common.Model, Postgres.Table

public instance : Common.Validation.Validatable InvoiceSent where
  validate x :=
    (fun valid _ => valid)
      <$> Common.Validation.validateFields x
      <*> Common.Validation.field "dueDate"
            (Common.Validation.check (x.issueDate <= x.dueDate)
              "invalid_due_date" "dueDate must be on or after issueDate" x)

@[expose]
public def InvoiceSent.tenantRel : Common.Relation InvoiceSent UserService.Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def InvoiceSent.invoiceRel : Common.Relation InvoiceSent Invoice :=
  { name := "invoice", cardinality := .one }

end InvoicingService
