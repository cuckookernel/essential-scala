package cc2

import cc2.ContractConstraint.*
import cc2.ContractRequirement.{NoRequirement, SpecificMatch}
import cc2.Reason.{NoMatchingPlan, PlanStart}

import java.time.LocalDate

sealed trait TariffPlan
object TariffPlan {
  case object Fixed extends TariffPlan
  case object Variable extends TariffPlan
}

sealed trait PaymentType
object PaymentType {
  case object Monthly extends PaymentType
  case object Yearly extends PaymentType
}

case class Contract(
    tariffPlan: TariffPlan,
    paymentType: PaymentType,
    start: LocalDate,
    end: LocalDate
)

sealed trait ContractRequirement[+A]

object ContractRequirement {
  case class SpecificMatch[A](requiredValue: A) extends ContractRequirement[A]
  case object NoRequirement extends ContractRequirement[Nothing]
}

sealed trait Reason
object Reason {
  case object PlanStart extends Reason
  case object PlanEnd extends Reason
  case object NoMatchingPlan extends Reason

  case object PaymentMethodStart extends Reason
  case object PaymentMethodEnd extends Reason
  case object NoPaymentMethod extends Reason
}

case class DateWithReason(date: LocalDate, reason: Reason)

// 1. type class
trait FilterSpec[A] {
    def notEligible: Reason
    def eligibilityStart: Reason
    def eligibilityEnd: Reason
    def check(requiredValue: A, contract: Contract): Boolean
}

/*
case class FilterSpecByPlan(req: ContractRequirement[TariffPlan]) extends FilterSpec[TariffPlan] {
  override val notEligible: Reason = Reason.NoMatchingPlan
  override val eligibilityStart: Reason = Reason.PlanStart
  override val eligibilityEnd: Reason = Reason.PlanEnd
  override def check(requiredVal: TariffPlan, contract: Contract): Boolean = {
    contract.tariffPlan == requiredVal
  }
}*/


/*
case class FilterSpecByPayment(req: ContractRequirement[PaymentType]) extends FilterSpec[PaymentType] {
  override val notEligible: Reason = Reason.NoPaymentMethod
  override val eligibilityStart: Reason = Reason.PaymentMethodStart
  override val eligibilityEnd: Reason = Reason.PaymentMethodEnd
  override def check(requiredVal: PaymentType, contract: Contract): Boolean = {
    contract.paymentType == requiredVal
  }
}
*/


sealed trait Eligibility
case class Limited(left: Option[DateWithReason], right: Option[DateWithReason]) extends Eligibility
case class Never(reason: Reason) extends Eligibility


// HW
// object TariffPlanConstraint {
//    implicit val ...
//    find() => ContractConstrain()(use implicit)
// }
// val contracts1 = TariffPlanConstraint.find(contracts)
// object PaymentMethodConstraint {
//    implicit val ...
//    find() => ContractConstraint()(use implicit)
// }
//}
// val contracts2 = Payment.....find(contracts)
/// replace A - type bound arguments by a single implicit
//


trait ContractConstraint {
  def find(contracts: List[Contract]): Either[Never, Limited]
}

object ContractConstraint {
  def apply[A](requirement: ContractRequirement[A])(implicit filter_spec: FilterSpec[A]): ContractConstraint = {
    (contracts: List[Contract]) =>
      requirement match {
        case NoRequirement => Right(Limited(None, None))
        case SpecificMatch(requiredVal) => {
          val matching_contracts = contracts.filter(c =>
            filter_spec.check(requiredVal, c)
          )
          matching_contracts match {
            case Nil => Left(Never(filter_spec.notEligible))
            case non_empty => {
              val date_with_reason_min = non_empty.minByOption(_.start).map(
                a => DateWithReason(a.start, filter_spec.eligibilityStart)
              )
              val date_with_reason_max = non_empty.maxByOption(_.end).map(
                a => DateWithReason(a.end, filter_spec.eligibilityEnd)
              )
              Right(Limited(date_with_reason_min, date_with_reason_max))
            }
          }
        }
      }
  }
}


object MyApp extends App {

  import ContractConstraint.*

  val contracts = List(
    Contract(
      tariffPlan = TariffPlan.Fixed,
      paymentType = PaymentType.Monthly,
      start = LocalDate.of(2025, 4, 5),
      end = LocalDate.of(2026, 4, 5),
    ),
    Contract(
      tariffPlan = TariffPlan.Fixed,
      paymentType = PaymentType.Yearly,
      start = LocalDate.of(2023, 4, 5),
      end = LocalDate.of(2026, 4, 5),
    ),
    Contract(
      tariffPlan = TariffPlan.Variable,
      paymentType = PaymentType.Monthly,
      start = LocalDate.of(2022, 4, 5),
      end = LocalDate.of(2028, 4, 5),
    ),
    Contract(
      tariffPlan = TariffPlan.Variable,
      paymentType = PaymentType.Yearly,
      start = LocalDate.of(2021, 4, 5),
      end = LocalDate.of(2027, 4, 5),
    ),
  )

  object TariffPlanFinder {
    implicit val filter_spec: FilterSpec[TariffPlan] = new FilterSpec[TariffPlan] {
      override val notEligible: Reason = Reason.NoMatchingPlan
      override val eligibilityStart: Reason = Reason.PlanStart
      override val eligibilityEnd: Reason = Reason.PlanEnd

      override def check(requiredVal: TariffPlan, contract: Contract): Boolean = {
        contract.tariffPlan == requiredVal
      }
    }

    def find(contracts: List[Contract]): Either[Never, Limited] = ContractConstraint[TariffPlan](
      ContractRequirement.SpecificMatch(requiredValue = TariffPlan.Fixed)
    ).find(contracts)
  }

  println(s"Contracts found by TariffPlan ${TariffPlanFinder.find(contracts)}")

  object PaymentTypeFinder {
    implicit val filter_spec: FilterSpec[PaymentType] = new FilterSpec[PaymentType] {
      override val notEligible: Reason = Reason.NoPaymentMethod
      override val eligibilityStart: Reason = Reason.PaymentMethodStart
      override val eligibilityEnd: Reason = Reason.PaymentMethodEnd

      override def check(requiredVal: PaymentType, contract: Contract): Boolean = {
        contract.paymentType == requiredVal
      }
    }

    def find(contracts: List[Contract]): Either[Never, Limited] = ContractConstraint[PaymentType](
      ContractRequirement.SpecificMatch(requiredValue = PaymentType.Yearly)
    ).find(contracts)
  }

  println(s"Contracts found by PaymentType: ${PaymentTypeFinder.find(contracts)}")
}