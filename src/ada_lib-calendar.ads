--  The clock, offered with an offset, so that a program can be run as
--  though it were another day or another hour. A program asks this one
--  question -- what is the date and time now? -- and answers it with an
--  offset of nothing when it is doing its real work, and with an offset
--  when it is being tried out against dates that have not come yet.
--
--  The offset is passed in rather than kept here: a library has no business
--  deciding what time its caller thinks it is, and a caller that keeps the
--  offset itself can show it, log it and refuse it.

with Ada.Calendar;

package Ada_Lib.Calendar is

   --  Now, moved on by Days whole days and by Time within the day. Either
   --  may be negative, to go back; Time may be more than a day. Zero for
   --  both is the clock itself, which is what a program not being tried out
   --  passes.
   --
   --  Days are added as days and not as 86_400 seconds apiece, so that the
   --  time of day comes out the same on the far side of a clock change.
   function Now (Days : in Integer;
                 Time : in Duration) return Ada.Calendar.Time;

   --  The same, split into its parts, which is how most callers want it and
   --  saves them a with of Ada.Calendar for the sake of one call.
   procedure Now (Days    : in     Integer;
                  Time    : in     Duration;
                  Year    :    out Ada.Calendar.Year_Number;
                  Month   :    out Ada.Calendar.Month_Number;
                  Day     :    out Ada.Calendar.Day_Number;
                  Seconds :    out Ada.Calendar.Day_Duration);

end Ada_Lib.Calendar;
