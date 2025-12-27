package cc1

import ContractConstraint.*
import ContractRequirement.{NoRequirement, SpecificMatch}
import Reason.{NoMatchingPlan, PlanStart}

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

sealed trait Eligibility
case class Limited(left: Option[DateWithReason], right: Option[DateWithReason]) extends Eligibility
case class Never(reason: Reason) extends Eligibility


trait ContractConstraint {
  def find(contracts: List[Contract]): Either[Never, Limited]
}

object ContractConstraint {
  def apply[A](
                requirement: ContractRequirement[A],
                aGetter: Contract => A,
                eligibilityStart: Reason,
                eligibilityEnd: Reason,
                notEligible: Reason
  ): ContractConstraint = (contracts: List[Contract]) => requirement match {
    case ContractRequirement.NoRequirement => Right(Limited(None, None))
    case ContractRequirement.SpecificMatch(requiredValue) => {
      val matching_contracts = contracts.filter(c =>
        aGetter(c) == requiredValue
      )
      matching_contracts match {
        case Nil => Left(Never(notEligible))
        case non_empty => {
          val date_with_reason_min = non_empty.minByOption(_.start).map(
            a => DateWithReason(a.start, eligibilityStart)
          )
          val date_with_reason_max = non_empty.maxByOption(_.end).map(
            a => DateWithReason(a.end, eligibilityEnd)
          )
          Right(Limited(date_with_reason_min, date_with_reason_max))
        }
      }
    }
  }

}
//
object MyApp extends App {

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

  val constraint1 = ContractConstraint[TariffPlan].apply(
    requirement = ContractRequirement.SpecificMatch(requiredValue = TariffPlan.Fixed),
    eligibilityEnd = Reason.PlanEnd,
    eligibilityStart = Reason.PlanStart,
    notEligible = Reason.NoMatchingPlan,
    aGetter = _.tariffPlan
  )

  val contracts1 = constraint1.find(contracts)
  println(contracts1)

  val constraint2 = ContractConstraint(
    requirement = ContractRequirement.SpecificMatch(requiredValue = PaymentType.Yearly),
    eligibilityStart = Reason.PaymentMethodStart,
    eligibilityEnd = Reason.PaymentMethodEnd,
    notEligible = Reason.NoPaymentMethod,
    aGetter = _.paymentType
  )

  println(constraint2.find(contracts))
}

// HW
// object TariffPlanConstraint {
//    implicit val ...
//    find() => ConstractConstrain()(use implicit)
// }
// val contracts1 = TariffPlanConstraint.find(contracts)
// object PaymentMethodConstraint {
//    implicit val ...
//    find() => ConstractConstraint()(use implicit)
// }
//}
// val contracts2 = Payment.....find(contracts)
/// replace A - type bound arguments by a single implicit
//
