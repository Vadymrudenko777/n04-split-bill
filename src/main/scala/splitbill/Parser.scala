package splitbill

import TripEvent.*
import ParseError.*

// Parser - перетворює сирий рядок CSV "event,p1,p2,p3,p4" на Either[ParseError, TripEvent].
// Жодних винятків (throw): помилка - це звичайне значення Left.
object Parser:

  private val Columns = 5 // event + p1..p4

  // Обгортки над smart constructors: додають номер рядка до помилки.
  // left.map - змінює лише ліву частину Either (Left), Right лишається як є.
  private def amount(line: Int, raw: String): Either[ParseError, Money] =
    Money.fromString(raw).left.map(r => InvalidAmount(line, r))

  private def member(line: Int, raw: String): Either[ParseError, Member] =
    Member.fromString(raw).left.map(r => InvalidToken(line, r))

  private def label(line: Int, raw: String): Either[ParseError, ExpenseLabel] =
    ExpenseLabel.fromString(raw).left.map(r => InvalidToken(line, r))

  // Один рядок -> подія або помилка.
  def parseLine(line: Int, raw: String): Either[ParseError, TripEvent] =
    // split(",", -1): "-1" зберігає порожні колонки в кінці ("A,1.00,," -> 4 частини, а не 2)
    val cols = raw.split(",", -1)
    if cols.length != Columns || cols(0).isEmpty then Left(MalformedRow(line, raw, cols.length))
    else
      val p1 = cols(1)
      val p2 = cols(2)
      // match - вибираємо гілку за кодом події
      cols(0) match
        case "CONTRIBUTION" =>
          // for-comprehension над Either: якщо member дав Left, amount навіть не викликається
          for
            m <- member(line, p1)
            a <- amount(line, p2)
          yield Contribution(m, a)

        case "SHARED_EXPENSE" =>
          for
            l <- label(line, p1)
            a <- amount(line, p2)
          yield SharedExpense(l, a)

        case "PERSONAL_EXPENSE" =>
          for
            m <- member(line, p1)
            a <- amount(line, p2)
          yield PersonalExpense(m, a)

        case "CARD_CASHBACK" =>
          amount(line, p1).map(a => CardCashback(a)) // map - змінює лише Right

        case other =>
          Left(UnknownEvent(line, other))

  // Пакетна обробка: partitionMap за ОДИН прохід ділить усе на (помилки, події).
  // zipWithIndex додає до кожного рядка його номер; +2, бо рядок 1 у файлі - заголовок.
  def parseBatch(lines: List[String]): (List[ParseError], List[TripEvent]) =
    lines.zipWithIndex.partitionMap { case (raw, idx) => parseLine(idx + 2, raw) }
