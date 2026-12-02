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

package body matrix_inverse is

   zero : constant big_real := to_big_real (0);
   one  : constant big_real := to_big_real (1);

   procedure set_identity (m : out matrix_t) is
      r : positive := 1;
      c : positive;
   begin
      while not (r > m'last (1)) loop
         c := 1;
         while not (c > m'last (2)) loop
            if r = c then
               m (r, c) := one;
            else
               m (r, c) := zero;
            end if;
            c := c + 1;
         end loop;
         r := r + 1;
      end loop;
   end set_identity;

   procedure swap_rows
     (m  : in out matrix_t;
      r1 : in positive;
      r2 : in positive)
   is
      temp : big_real;
      c    : positive := 1;
   begin
      if r1 /= r2 then
         while not (c > m'last (2)) loop
            temp := m (r1, c);
            m (r1, c) := m (r2, c);
            m (r2, c) := temp;
            c := c + 1;
         end loop;
      end if;
   end swap_rows;

   function find_nonzero_row
     (work  : in matrix_t;
      start : in positive) return natural
   is
      r     : positive := start;
      found : natural := 0;
   begin
      while not (r > work'last (1)) and then found = 0 loop
         if work (r, start) /= zero then
            found := r;
         end if;
         r := r + 1;
      end loop;
      return found;
   end find_nonzero_row;

   procedure scale_row
     (m      : in out matrix_t;
      r      : in positive;
      factor : in big_real)
   is
      c : positive := 1;
   begin
      while not (c > m'last (2)) loop
         m (r, c) := m (r, c) / factor;
         c := c + 1;
      end loop;
   end scale_row;

   procedure eliminate_column
     (work  : in out matrix_t;
      inv   : in out matrix_t;
      piv_r : in positive)
   is
      r      : positive := 1;
      c      : positive;
      factor : big_real;
   begin
      while not (r > work'last (1)) loop
         if r /= piv_r and then work (r, piv_r) /= zero then
            factor := work (r, piv_r);
            c := 1;
            while not (c > work'last (2)) loop
               work (r, c) := work (r, c) - factor * work (piv_r, c);
               inv (r, c) := inv (r, c) - factor * inv (piv_r, c);
               c := c + 1;
            end loop;
         end if;
         r := r + 1;
      end loop;
   end eliminate_column;

   procedure invert
     (a        : in matrix_t;
      singular : out boolean;
      inv      : out matrix_t)
   is
      n     : constant positive := a'last (1);
      work  : matrix_t (1 .. n, 1 .. n) := a;
      col   : positive := 1;
      piv_r : natural;
      piv   : big_real;
   begin
      set_identity (inv);
      singular := false;

      while not (col > n) and then not singular loop
         piv_r := find_nonzero_row (work, col);
         if piv_r = 0 then
            singular := true;
         else
            swap_rows (work, col, piv_r);
            swap_rows (inv, col, piv_r);
            piv := work (col, col);
            scale_row (work, col, piv);
            scale_row (inv, col, piv);
            eliminate_column (work, inv, col);
            col := col + 1;
         end if;
      end loop;
   end invert;

end matrix_inverse;
