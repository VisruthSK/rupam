import Std.Time.Date.PlainDate

namespace Rupam

open Std.Time

def addCalendarMonths (date : PlainDate) (months : Int) : PlainDate :=
  date.addMonthsClip (.ofInt months)

def calendarMonthIndex (date : PlainDate) : Int :=
  date.year.toInt * 12 + (date.month.val - 1)

theorem addCalendarMonths_index (date : PlainDate) (months : Int) :
    calendarMonthIndex (addCalendarMonths date months) = calendarMonthIndex date + months := by
  change (date.year.toInt + (date.month.val - 1 + months) / 12) * 12 +
    ((date.month.val - 1 + months) % 12 + 1 - 1) =
      date.year.toInt * 12 + (date.month.val - 1) + months
  have divide := Int.emod_add_mul_ediv (date.month.val - 1 + months) 12
  omega

theorem addCalendarMonths_day (date : PlainDate) (months : Int) :
    let result := addCalendarMonths date months
    result.day.val = min date.day.val (result.month.days result.year.isLeap).val := by
  have clippedDay (month : Month.Ordinal) (leap : Bool) (day : Day.Ordinal) :
      (month.clipDay leap day).val = min day.val (month.days leap).val := by
    by_cases clipped : (month.days leap).val < day.val
    · simp only [Month.Ordinal.clipDay, ite_eq_left clipped,
        Int.min_eq_right (Int.le_of_lt clipped)]
    · simp only [Month.Ordinal.clipDay, ite_eq_right clipped, Int.min_eq_left (Int.not_lt.mp clipped)]
  exact clippedDay _ _ _

theorem addCalendarMonths_valid (date : PlainDate) (months : Int) :
    let result := addCalendarMonths date months
    result.year.Valid result.month result.day :=
  (addCalendarMonths date months).valid

def addCalendarYears (date : PlainDate) (years : Int) : PlainDate :=
  addCalendarMonths date (years * 12)

theorem addCalendarYears_index (date : PlainDate) (years : Int) :
    calendarMonthIndex (addCalendarYears date years) = calendarMonthIndex date + years * 12 :=
  addCalendarMonths_index date (years * 12)

end Rupam
