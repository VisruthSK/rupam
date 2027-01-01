namespace Rupam

def daySeconds : Int := 86400

structure Clock where
  seconds : Int
  low : 0 ≤ seconds
  high : seconds < daySeconds

def Clock.sub (a b : Clock) : Int := a.seconds - b.seconds
def Clock.midnight : Clock := ⟨0, by decide, by decide⟩
def Clock.hour (t : Clock) : Int := t.sub .midnight / 3600
def Clock.minute (t : Clock) : Int := t.sub .midnight % 3600 / 60
def Clock.second (t : Clock) : Int := t.sub .midnight % 60

theorem Clock.sub_bounds (a b : Clock) :
    -daySeconds < a.sub b ∧ a.sub b < daySeconds := by
  have := a.low; have := a.high; have := b.low; have := b.high
  simp only [Clock.sub, daySeconds] at *
  omega

theorem Clock.parts_compose (t : Clock) :
    t.hour * 3600 + t.minute * 60 + t.second = t.seconds := by
  simp only [Clock.hour, Clock.minute, Clock.second, Clock.sub, Clock.midnight]
  omega

theorem Clock.parts_in_range (t : Clock) :
    (0 ≤ t.hour ∧ t.hour < 24) ∧ (0 ≤ t.minute ∧ t.minute < 60) ∧
      0 ≤ t.second ∧ t.second < 60 := by
  have := t.low; have := t.high
  simp only [Clock.hour, Clock.minute, Clock.second, Clock.sub, Clock.midnight, daySeconds] at *
  omega

end Rupam
