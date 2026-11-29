-- Copyright © 2026 Barry Schwartz
--
-- Permission is hereby granted, free of charge, to any person
-- obtaining a copy of this software and associated documentation
-- files (the "Software"), to deal in the Software without
-- restriction, including without limitation the rights to use, copy,
-- modify, merge, publish, distribute, sublicense, and/or sell copies
-- of the Software, and to permit persons to whom the Software is
-- furnished to do so, subject to the following conditions: The above
-- copyright notice and this permission notice shall be included in
-- all copies or substantial portions of the Software.
--
-- THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
-- EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
-- MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
-- NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
-- BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
-- ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
-- CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
-- SOFTWARE.

pragma wide_character_encoding (utf8);
pragma ada_2022;

with exact_congruence_diag; use exact_congruence_diag;
with ada.numerics.big_numbers.big_reals;
use ada.numerics.big_numbers.big_reals;
with ada.numerics.big_numbers.big_integers;
use ada.numerics.big_numbers.big_integers;
with ada.text_io; use ada.text_io;

procedure test1 is
   A, P : matrix (1..2, 1..2);
begin
   A(1,1) := to_big_real (to_big_integer(0));
   A(1,2) := to_big_real (to_big_integer(-1));
   A(2,1) := to_big_real (to_big_integer(-1));
   A(2,2) := to_big_real (to_big_integer(0));
   diagonalize (A, P);
   put_line (A'img);
   put_line (P'img);
end test1;
