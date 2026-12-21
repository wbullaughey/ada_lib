with Ada.Calendar.Arithmetic;

package body Ada_Lib.Calendar is

   -------------------------------------------------------------------
   function Now (Days : in Integer;
                 Time : in Duration) return Ada.Calendar.Time is
   -------------------------------------------------------------------

      use type Ada.Calendar.Time;   --  for Time + Duration

   begin
      --  The days first, by the calendar, and then the time of day: adding
      --  the two separately is what keeps a day a day across a clock change.
      return Ada.Calendar.Arithmetic."+"
               (Ada.Calendar.Clock,
                Ada.Calendar.Arithmetic.Day_Count (Days))
             + Time;
   end Now;

   -------------------------------------------------------------------
   procedure Now (Days    : in     Integer;
                  Time    : in     Duration;
                  Year    :    out Ada.Calendar.Year_Number;
                  Month   :    out Ada.Calendar.Month_Number;
                  Day     :    out Ada.Calendar.Day_Number;
                  Seconds :    out Ada.Calendar.Day_Duration) is
   -------------------------------------------------------------------

   begin
      Ada.Calendar.Split (Now (Days, Time), Year, Month, Day, Seconds);
   end Now;

end Ada_Lib.Calendar;
