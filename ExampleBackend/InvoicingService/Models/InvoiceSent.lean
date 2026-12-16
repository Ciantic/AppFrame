module

public import Std.Time
public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Seller
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame

namespace InvoicingService

public structure InvoiceSentId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId)]
public structure InvoiceSent where
  id : InvoiceSentId
  tenantId : UserService.TenantId
  invoiceId : InvoiceId
  sentAt : Std.Time.Timestamp
  number : String
  customerId : Option CustomerId := none
  customerName : String
  customerEmail : Primitives.EmailAddress
  customerAddress : String
  customerBusinessId : String
  customerEInvoiceAddress : Option String := none
  customerEInvoiceOperator : Option String := none
  sellerId : Option SellerId := none
  sellerName : String
  sellerBusinessId : String
  sellerEInvoiceAddress : Option String := none
  sellerEInvoiceOperator : Option String := none
  language : Primitives.LanguageCode
  issueDate : Std.Time.Timestamp
  dueDate : Std.Time.Timestamp
  notes : String
  netAmount : Money
  taxAmount : Money
  totalAmount : Money

@[db_relation, expose]
public def InvoiceSent.tenantRel : Relations.Relation InvoiceSent UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def InvoiceSent.invoiceRel : Relations.Relation InvoiceSent Invoice :=
  { name := "invoice"
    cardinality := .one
    joinColumns := [("tenantId", "tenantId"), ("invoiceId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def InvoiceSent.customerRel : Relations.Relation InvoiceSent Customer :=
  { name := "customer"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "tenantId"), ("customerId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def InvoiceSent.sellerRel : Relations.Relation InvoiceSent Seller :=
  { name := "seller"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "tenantId"), ("sellerId", "id")]
    foreignKey := some {} }

deriving instance DbTable for InvoiceSent

public instance : Validation.Validatable InvoiceSent where
  validate x :=
    (fun valid _ => valid)
      <$> Validation.validateFields x
      <*> Validation.field "dueDate"
            (Validation.check (x.issueDate <= x.dueDate)
              "invalid_due_date" "dueDate must be on or after issueDate" x)

end InvoicingService
