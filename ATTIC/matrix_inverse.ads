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

with ada.numerics.big_numbers.big_reals;

package matrix_inverse is
   use ada.numerics.big_numbers.big_reals;

   type matrix_t is array (positive range <>, positive range <>) of big_real;

   procedure invert
     (a        : in matrix_t;
      singular : out boolean;
      inv      : out matrix_t)
     with
       pre => a'first (1) = 1
              and then a'first (2) = 1
              and then a'last (1) = a'last (2)
              and then inv'first (1) = 1
              and then inv'first (2) = 1
              and then inv'last (1) = a'last (1)
              and then inv'last (2) = a'last (2);

end matrix_inverse;
