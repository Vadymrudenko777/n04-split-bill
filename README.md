# n04. Журнал подій (CSV) і обчислення стану

**Варіант 4. Сервіс спільних витрат (Split-bill) у подорожі**
Доменний контракт: `split_bill_trip`. Інваріант n03: `forbid_expense_exceeds_fund_balance`.

## CSV
Файл: `testdata/variant_04_split_bill_trip.csv` (500 000 рядків).

Команда генерації (з репозиторію курсу):

```
cd n04_state_event_logs/scripts
python3 generate_event_logs.py --variant 4 --rows 500000
```

## Структура
- `domain.scala` — smart constructors (`Money`, `Member`, `ExpenseLabel`), ADT подій `TripEvent` і помилок `ParseError`, `DomainError`.
- `Parser.scala` — рядок CSV -> `Either[ParseError, TripEvent]`, пакетна обробка через `partitionMap`.
- `TripFund.scala` — стан фонду, `foldLeft` по валідних подіях, аналітика (залишок, частка на людину, топ-2 статті) та інваріант.
- `Main.scala` — запуск на повному CSV.

## Запуск
```
sbt test
sbt run
```
