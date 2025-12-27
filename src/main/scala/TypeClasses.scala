import netscape.javascript.JSObject

object TypeClasses {

  // Overview:
  // Type class pattern consists of three parts
  // 1. (Def) Typeclass definition: Usually a trait parameterized by one Type

  trait JSONSerializer[T] {
    def toJson(value: T): String
  }

  // 2. (Instances) type class definitions for concrete types
  implicit object StringSerializer extends JSONSerializer[String] {
    override def toJson(value: String): String = "\"" + value + "\""
  }

  implicit object IntSerializer extends JSONSerializer[Int] {
    override def toJson(value: Int): String = value.toString
  }

  case class Person(name: String, age: Int)

  implicit object PersonSerializer extends JSONSerializer[Person] {
    override def toJson(value: Person): String =
      s"""{ ${StringSerializer.toJson("name")}: ${StringSerializer.toJson(value.name)},
         | ${StringSerializer.toJson("age")}: ${IntSerializer.toJson(value.age)}
         |}""".stripMargin.trim
  }

  // part 3 (API)- expose an API using instances as implicit values
  def convertListToJSON[T](list: List[T])(implicit ser: JSONSerializer[T]): String = {
      list.map(item => ser.toJson(item)).mkString("[", ",", "]")
  }

  // part4 ("Syntax")- extending existing types with extension methods

  implicit class JsonWrap[T: JSONSerializer](value: T) {
    def toJson: String = implicitly[JSONSerializer[T]].toJson(value)
  }

  def main(args: Array[String]): Unit = {
    val p1 = Person(name="teo", age=45)
    val p2 = Person(name="Pats", age=44)
    println(PersonSerializer.toJson(p1))

    println(convertListToJSON(List(p1, p2)))

    println(p1.toJson)
  }
}



