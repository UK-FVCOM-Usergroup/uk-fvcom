program julian_logical
  implicit none
  logical(4), external :: FJul_ParseDT, FJul_IsLeapYear
  integer(4) :: day
  real(8) :: seconds
  logical(4) :: ok
  ok = FJul_ParseDT('2025-07-15 00:00:00', 'YMD', day, seconds)
  if (transfer(ok, 0_4) /= transfer(.true._4, 0_4)) error stop 'Julian LOGICAL true'
  if (day /= 9327 .or. seconds /= 0.d0) error stop 'Julian date'
  ok = FJul_ParseDT('invalid', 'YMD', day, seconds)
  if (transfer(ok, 0_4) /= transfer(.false._4, 0_4)) error stop 'Julian LOGICAL false'
  if (.not. FJul_IsLeapYear(2024_4)) error stop 'leap year'
  if (FJul_IsLeapYear(2025_4)) error stop 'ordinary year'
end program
