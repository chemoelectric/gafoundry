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

pragma ada_2022;
pragma wide_character_encoding (utf8);

with ada.text_io; use ada.text_io;
with ada.numerics.big_numbers.big_integers;
use ada.numerics.big_numbers.big_integers;
with ada.numerics.big_numbers.big_reals;
use ada.numerics.big_numbers.big_reals;
with matrix_inverse; use matrix_inverse;

procedure matrix_inverse_test is

   function exact (numerator : in big_integer;
                   denominator : in big_integer := 1)
     return big_real
     with pre => denominator /= 0
   is
   begin
      return to_big_real (numerator) / to_big_real (denominator);
   end exact;

   a : matrix_t (1..4, 1..4);
   b : matrix_t (1..4, 1..4);
   c : matrix_t (1..4, 1..4);
   singular : boolean;

begin
   a := [
          [exact (1), exact (2), exact (0), exact (0)],
          [exact (0), exact (1), exact (0), exact (0)],
          [exact (0), exact (0), exact (0), exact (-1)],
          [exact (3), exact (0), exact (-1), exact (0)]
        ];
   invert (a, singular, b);
   put_line (a'img);
   put_line (singular'img);
   put_line (b'img);
   invert (b, singular, c);
   put_line (singular'img);
   put_line (c'img);
   put_line ((boolean'image (a = c)));
end matrix_inverse_test;
