package splitbill

// domain.scala - "атоми" моделі: типи даних, події та помилки варіанта 4 (split_bill_trip).

// ---------- Помилки ----------

// enum - закритий перелік варіантів (ADT). Кожен case - окремий вид помилки зі своїми даними.
// Це "ліва колія" Either: рядок CSV, який не вдалося розібрати.
enum ParseError:
  case MalformedRow(line: Int, raw: String, actualCols: Int) // не 5 колонок або порожній event
  case UnknownEvent(line: Int, code: String)                 // невідомий код події
  case InvalidAmount(line: Int, raw: String)                  // сума не число / нуль / мінус
  case InvalidToken(line: Int, raw: String)                   // ім'я учасника або стаття з поганими символами

// Порушення бізнес-правила (інваріант n03: forbid_expense_exceeds_fund_balance).
enum DomainError:
  case ExpenseExceedsFund(balance: BigDecimal, requested: BigDecimal)

// ---------- Smart constructors ----------
// "private" перед дужками закриває звичайний конструктор: створити Money("сміття") неможливо.
// Єдиний шлях - fromString, який повертає Either: Left(сирий рядок) або Right(готове значення).

// Гроші: decimal з максимум 2 знаками, строго > 0 (тип money_positive з контракту)
final case class Money private (value: BigDecimal)

object Money:
  private val Pattern = """-?\d+(\.\d{1,2})?""".r // регулярний вираз: число з крапкою
  private val Max     = BigDecimal("9999999.99")

  def fromString(raw: String): Either[String, Money] =
    if !Pattern.matches(raw) then Left(raw)              // "abc", "NaN", "1.2.3", ""
    else
      val v = BigDecimal(raw)
      if v <= 0 || v > Max then Left(raw)                 // "0", "-0.01", "-100.00"
      else Right(new Money(v))

// Учасник поїздки (тип token: латиниця, цифри, . _ -, довжина 1..64)
final case class Member private (name: String)

object Member:
  private val Pattern = "[A-Za-z0-9._-]{1,64}".r
  def fromString(raw: String): Either[String, Member] =
    if Pattern.matches(raw) then Right(new Member(raw)) else Left(raw)

// Стаття спільних витрат: FUEL, HOTEL, DINNER... (тип short_label, довжина 1..32)
final case class ExpenseLabel private (name: String)

object ExpenseLabel:
  private val Pattern = "[A-Za-z0-9._-]{1,32}".r
  def fromString(raw: String): Either[String, ExpenseLabel] =
    if Pattern.matches(raw) then Right(new ExpenseLabel(raw)) else Left(raw)

// ---------- Події ----------
// Коди з контракту n04_variants.draft.json (id = 4):
//   CONTRIBUTION,member,amount       - внесок у спільний фонд
//   SHARED_EXPENSE,label,amount      - спільна витрата (пальне, готель...)
//   PERSONAL_EXPENSE,member,amount   - особиста витрата з фонду (сувенір)
//   CARD_CASHBACK,amount             - кешбек за карткою фонду
enum TripEvent:
  case Contribution(member: Member, amount: Money)
  case SharedExpense(label: ExpenseLabel, amount: Money)
  case PersonalExpense(member: Member, amount: Money)
  case CardCashback(amount: Money)
