package splitbill

import scala.io.Source
import scala.util.Using

// Точка входу: sbt run  (або sbt "run шлях/до/файлу.csv")
@main def run(args: String*): Unit =
  val path = args.headOption.getOrElse("testdata/variant_04_split_bill_trip.csv")

  // Using.resource - відкриває файл і гарантовано закриває після читання
  val lines = Using.resource(Source.fromFile(path, "UTF-8"))(_.getLines().toList)

  // 1) Парсинг: drop(1) прибирає заголовок "event,p1,p2,p3,p4"
  val (errors, events) = Parser.parseBatch(lines.drop(1))

  // 2) Згортка валідних подій у стан
  val fund = TripFund.replay(events)

  // Скільки помилок кожного виду. productPrefix - назва case ("MalformedRow"...)
  val errorStats = errors.groupMapReduce(_.productPrefix)(_ => 1)(_ + _)

  println("============================================================")
  println(" Variant 4: split_bill_trip (Split-bill trip fund)")
  println("============================================================")
  println(s"CSV file:                 $path")
  println(s"Rows (without header):    ${lines.size - 1}")
  println(s"Valid events (Right):     ${events.size}")
  println(s"Invalid rows (Left):      ${errors.size}")
  errorStats.toList.sortBy(_._1).foreach { case (name, n) => println(f"   - $name%-16s $n") }
  println(s"Rejected expenses (fund too low): ${fund.rejectedCount}")
  println("------------------------------------------------------------")
  println(s"Fund balance:             ${fund.balance}")
  println(s"Members:                  ${fund.members}")
  println(s"Total contributions:      ${fund.totalContributions}")
  println(s"Total shared expenses:    ${fund.totalShared}")
  println(s"Total personal expenses:  ${fund.totalPersonal}")
  println(s"Total cashback:           ${fund.cashbackTotal}")
  println(s"Share per person:         ${fund.sharePerPerson}")
  println(s"Top-2 expense labels:     ${fund.topCategories(2).map((l, s) => s"$l = $s").mkString(", ")}")
  println(s"Invariant (balance >= 0): ${if fund.invariantHolds then "OK" else "BROKEN"}")
  println("============================================================")
