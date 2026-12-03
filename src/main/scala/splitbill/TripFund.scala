package splitbill

import TripEvent.*
import DomainError.*

// Стан спільного фонду. case class незмінний: кожна подія повертає НОВИЙ стан через copy(...).
final case class TripFund(
    balance: BigDecimal,                       // скільки грошей зараз у фонді
    contributions: Map[String, BigDecimal],    // учасник -> скільки вніс
    sharedByLabel: Map[String, BigDecimal],    // стаття -> скільки витратили спільно
    personalByMember: Map[String, BigDecimal], // учасник -> скільки взяв собі
    cashbackTotal: BigDecimal,                 // увесь кешбек
    rejectedCount: Int                         // скільки витрат заборонив інваріант
):

  // ---------- Аналітика з n03 ----------

  def members: Int = contributions.size

  def totalContributions: BigDecimal = contributions.values.sum
  def totalShared: BigDecimal        = sharedByLabel.values.sum
  def totalPersonal: BigDecimal      = personalByMember.values.sum

  // Частка спільних витрат на одну людину (округлення до копійок)
  def sharePerPerson: BigDecimal =
    if members == 0 then BigDecimal(0)
    else (totalShared / members).setScale(2, BigDecimal.RoundingMode.HALF_UP)

  // Топ-N найдорожчих статей: сортуємо від більшої суми до меншої, беремо перші n
  def topCategories(n: Int = 2): List[(String, BigDecimal)] =
    sharedByLabel.toList.sortBy { case (label, sum) => (-sum, label) }.take(n)

  // Інваріант: у фонді ніколи не буває мінуса
  def invariantHolds: Boolean = balance >= 0

  // ---------- Обробка однієї події ----------
  // Right(новий стан) або Left(DomainError), якщо витрата більша за залишок.
  def applyEvent(event: TripEvent): Either[DomainError, TripFund] = event match
    case Contribution(m, a) =>
      Right(copy(balance = balance + a.value, contributions = add(contributions, m.name, a.value)))

    case CardCashback(a) =>
      Right(copy(balance = balance + a.value, cashbackTotal = cashbackTotal + a.value))

    case SharedExpense(l, a) =>
      spend(a).map(f => f.copy(sharedByLabel = add(f.sharedByLabel, l.name, a.value)))

    case PersonalExpense(m, a) =>
      spend(a).map(f => f.copy(personalByMember = add(f.personalByMember, m.name, a.value)))

  // Заборона з n03: витрата не може перевищувати залишок фонду
  private def spend(a: Money): Either[DomainError, TripFund] =
    if a.value > balance then Left(ExpenseExceedsFund(balance, a.value))
    else Right(copy(balance = balance - a.value))

  // Додати суму до запису словника (якщо ключа нема - почати з 0)
  private def add(m: Map[String, BigDecimal], key: String, v: BigDecimal): Map[String, BigDecimal] =
    m.updated(key, m.getOrElse(key, BigDecimal(0)) + v)

object TripFund:
  val empty: TripFund = TripFund(BigDecimal(0), Map.empty, Map.empty, Map.empty, BigDecimal(0), 0)

  // foldLeft - згортка: проходимо всі валідні події і накопичуємо стан.
  // Заборонена витрата не зупиняє обробку: стан не змінюється, лічильник відмов +1.
  def replay(events: List[TripEvent]): TripFund =
    events.foldLeft(empty) { (state, event) =>
      state.applyEvent(event) match
        case Right(next) => next
        case Left(_)     => state.copy(rejectedCount = state.rejectedCount + 1)
    }
