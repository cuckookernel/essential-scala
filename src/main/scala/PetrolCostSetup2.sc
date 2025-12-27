sealed trait Crediting

final case class DollarsPerGallon(value: BigDecimal) extends AnyVal
final case class PetrolDiscount(dollarsPerGallon: DollarsPerGallon) extends Crediting

val milesPerGallon = 20
final case class PetrolAllowance(freeMiles: Int) extends Crediting

case class PetrolCost(
  totalAmount: BigDecimal,
  creditAmount: BigDecimal
)

trait Cost[T <: Crediting] {
    def credit(crediting: T, gallons: Int,
               dollarsPerGallon: DollarsPerGallon): BigDecimal
}


object PetrolCost {
  def apply[T <: Crediting](crediting: T, gallons: Int, dollarsPerGallon: DollarsPerGallon)(implicit c: Cost[T]): PetrolCost =

    // def apply(crediting: Crediting, gallons: Int, dollarsPerGallon: DollarsPerGallon): PetrolCost =
    /* val creditAmount = crediting match {
      case PetrolDiscount(dpg) => dpg.value * gallons
      case PetrolAllowance(freeMiles) => Math.min((freeMiles / milesPerGallon), gallons) * dollarsPerGallon.value
    } */

    PetrolCost(
      totalAmount = gallons * dollarsPerGallon.value,
      creditAmount = c.credit(crediting, gallons, dollarsPerGallon)
    )
}


object Main {

  given costPetrolDiscount: Cost[PetrolDiscount] with {
    override def credit(crediting: PetrolDiscount, gallons: Int, dollarsPerGallon: DollarsPerGallon) = {
      crediting.dollarsPerGallon.value * gallons
    }
  }

  def main(args: Array[String]): Unit = {
      val pd_cred = PetrolDiscount(DollarsPerGallon(1.0));

      val pc = PetrolCost(pd_cred, 10, DollarsPerGallon(3.0))

      println(pc)

    }
}