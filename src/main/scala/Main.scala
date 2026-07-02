import scala.io.Source

class Datum(var min: Float = 0.0, var max: Float = 0.0, var sumTotal: Float = 0.0, var counter: Int = 0):
  def mean: Float = sumTotal / counter
  override def toString: String = "Min: " + min + ", Max: " + max + ", Mean: " + mean
end Datum

class Data():
  private var stations = Map[String, Datum]()
  def add(key: String, value: Float): Unit =
    val result = stations.get(key)
    var myDatum = new Datum(value, value, 0.0, 0)
    result match {
      case Some(x) => myDatum = x
      case None => stations += (key, myDatum)
    }
    myDatum.sumTotal += value
    myDatum.counter += 1
    if  myDatum.max < value then
      myDatum.max = value
    end if
    if myDatum.min > value then
      myDatum.min = value
    end if
  end add
  def printItems(): Unit =
    val keys = stations.keys.toList.sorted
    for item <- keys do
      val result = stations.get(item)
      result match
        case Some(value) => println(item + " " + value.toString)
        case None => println("Error!")
      end match
  end printItems
end Data


@main def hello(): Unit =
  val t1 = System.nanoTime()
  val stations = new Data()
  val filename = "input.txt"
  val source = Source.fromFile(filename)
  for (line <- source.getLines()) do
    val lineData = line.split(";")
    val key = lineData(0)
    val value = lineData(1).toFloat
    stations.add(key, value)
  source.close()
  stations.printItems()
  val t2 = System.nanoTime()
  println(s"Elapsed time: ${(t2 - t1) / 1e6} ms")
end hello
