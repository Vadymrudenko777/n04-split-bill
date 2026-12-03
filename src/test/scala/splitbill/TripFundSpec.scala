package splitbill

import org.scalatest.funsuite.AnyFunSuite
import scala.io.Source
import scala.util.Using
import ParseError.*
import DomainError.*

class TripFundSpec extends AnyFunSuite:

  // Допоміжна функція: розібрати ручні рядки і згорнути у стан
  private def replayLines(lines: List[String]): (List[ParseError], TripFund) =
    val (errors, events) = Parser.parseBatch(lines)
    (errors, TripFund.replay(events))

  // 1. Сценарій на короткій послідовності подій (ручні рядки)
  test("сценарій: внески -> спільні витрати -> сувенір -> кешбек -> підсумки"):
    val (errors, fund) = replayLines(List(
      "CONTRIBUTION,ANNA,3000.00,,",
      "CONTRIBUTION,OLEG,3000.00,,",
      "SHARED_EXPENSE,FUEL,2400.00,,",
      "SHARED_EXPENSE,HOTEL,3000.00,,",
      "PERSONAL_EXPENSE,ANNA,300.00,,",
      "CARD_CASHBACK,150.00,,,",
      "SHARED_EXPENSE,FUEL,200.00,,"
    ))
    assert(errors.isEmpty)
    assert(fund.balance == BigDecimal("250.00"))       // 6000 - 5600 - 300 + 150
    assert(fund.members == 2)
    assert(fund.totalShared == BigDecimal("5600.00"))
    assert(fund.sharePerPerson == BigDecimal("2800.00")) // 5600 / 2
    assert(fund.topCategories(2) == List("HOTEL" -> BigDecimal("3000.00"), "FUEL" -> BigDecimal("2600.00")))
    assert(fund.rejectedCount == 0)

  // 2. Фрагмент реального variant_04_split_bill_trip.csv (перші 300 рядків)
  test("фрагмент реального CSV: перші 300 рядків"):
    val lines = Using.resource(Source.fromResource("variant_04_sample.csv"))(_.getLines().toList)
    val (errors, events) = Parser.parseBatch(lines.drop(1))
    val fund = TripFund.replay(events)

    assert(events.size == 281)
    assert(errors.size == 19)
    assert(fund.rejectedCount == 31)
    assert(fund.members == 6)
    assert(fund.balance == BigDecimal("8044.12"))
    assert(fund.topCategories(2).map(_._1) == List("PARKING", "HOTEL"))
    assert(fund.invariantHolds)
    // Баланс сходиться: внески + кешбек - спільні - особисті
    assert(fund.balance == fund.totalContributions + fund.cashbackTotal - fund.totalShared - fund.totalPersonal)

  // 3. Граничний випадок: невалідні рядки потрапляють у Left потрібного типу
  test("граничний випадок: невалідні рядки відкидаються у Left"):
    def err(raw: String): Option[ParseError] = Parser.parseLine(2, raw).left.toOption

    assert(err("NOT_AN_EVENT,ANNA,100.00,,").exists { case UnknownEvent(_, _) => true; case _ => false })
    assert(err("CONTRIBUTION,ANNA").exists { case MalformedRow(_, _, 2) => true; case _ => false })
    assert(err(",ANNA,100.00,,").exists { case MalformedRow(_, _, _) => true; case _ => false })
    assert(err("CONTRIBUTION,invalid,comma,100.00,,").exists { case MalformedRow(_, _, 6) => true; case _ => false })
    assert(err("CONTRIBUTION,ANNA,NaN,,").exists { case InvalidAmount(_, _) => true; case _ => false })
    assert(err("CONTRIBUTION,ANNA,-0.01,,").exists { case InvalidAmount(_, _) => true; case _ => false })
    assert(err("CARD_CASHBACK,0,,,").exists { case InvalidAmount(_, _) => true; case _ => false })
    assert(err("PERSONAL_EXPENSE,bad token,100.00,,").exists { case InvalidToken(_, _) => true; case _ => false })

  // 4. Граничний випадок: заборонена операція (витрата більша за фонд)
  test("граничний випадок: витрата більша за залишок фонду заборонена"):
    val (_, fund) = replayLines(List("CONTRIBUTION,ANNA,1000.00,,"))
    val expense = Parser.parseLine(3, "SHARED_EXPENSE,HOTEL,1500.00,,").toOption.get

    assert(fund.applyEvent(expense) == Left(ExpenseExceedsFund(BigDecimal("1000.00"), BigDecimal("1500.00"))))

    val (_, after) = replayLines(List("CONTRIBUTION,ANNA,1000.00,,", "SHARED_EXPENSE,HOTEL,1500.00,,"))
    assert(after.balance == BigDecimal("1000.00")) // гроші не списались
    assert(after.rejectedCount == 1)
    assert(after.invariantHolds)
