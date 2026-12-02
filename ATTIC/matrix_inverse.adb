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

   type used_array_t is array (positive range <>) of boolean;

   procedure set_identity (m : out matrix_t) is
      r : positive := m'first (1);
      c : positive;
   begin
      while not (r > m'last (1)) loop
         c := m'first (2);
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
      c    : positive := m'first (2);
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

   procedure find_max_pivot
     (work     : in matrix_t;
      row_used : in used_array_t;
      col_used : in used_array_t;
      best_val : out big_real;
      best_r   : out positive;
      best_c   : out positive)
   is
      r   : positive := work'first (1);
      c   : positive;
      mag : big_real;
   begin
      best_val := zero;
      best_r := work'first (1);
      best_c := work'first (2);

      while not (r > work'last (1)) loop
         if not row_used (r) then
            c := work'first (2);
            while not (c > work'last (2)) loop
               if not col_used (c) then
                  mag := abs (work (r, c));
                  if mag > best_val then
                     best_val := mag;
                     best_r := r;
                     best_c := c;
                  end if;
               end if;
               c := c + 1;
            end loop;
         end if;
         r := r + 1;
      end loop;
   end find_max_pivot;

   procedure normalize_row
     (work  : in out matrix_t;
      inv   : in out matrix_t;
      piv_r : in positive;
      piv_c : in positive)
   is
      piv : constant big_real := work (piv_r, piv_c);
      c   : positive := work'first (2);
   begin
      while not (c > work'last (2)) loop
         work (piv_r, c) := work (piv_r, c) / piv;
         inv (piv_r, c) := inv (piv_r, c) / piv;
         c := c + 1;
      end loop;
   end normalize_row;

   procedure eliminate_row
     (work     : in out matrix_t;
      inv      : in out matrix_t;
      piv_r    : in positive;
      piv_c    : in positive;
      target_r : in positive)
   is
      factor : constant big_real := work (target_r, piv_c);
      c      : positive := work'first (2);
   begin
      if factor /= zero then
         while not (c > work'last (2)) loop
            work (target_r, c) := work (target_r, c) - factor * work (piv_r, c);
            inv (target_r, c) := inv (target_r, c) - factor * inv (piv_r, c);
            c := c + 1;
         end loop;
      end if;
   end eliminate_row;

   procedure eliminate_all_other_rows
     (work  : in out matrix_t;
      inv   : in out matrix_t;
      piv_r : in positive;
      piv_c : in positive)
   is
      r : positive := work'first (1);
   begin
      while not (r > work'last (1)) loop
         if r /= piv_r then
            eliminate_row (work, inv, piv_r, piv_c, r);
         end if;
         r := r + 1;
      end loop;
   end eliminate_all_other_rows;

   procedure reorder_rows
     (work : in out matrix_t;
      inv  : in out matrix_t)
   is
      c : positive := work'first (2);
      r : positive;
   begin
      while not (c > work'last (2)) loop
         r := c;
         while not (r > work'last (1)) and then work (r, c) /= one loop
            r := r + 1;
         end loop;

         if not (r > work'last (1)) and then r /= c then
            swap_rows (work, c, r);
            swap_rows (inv, c, r);
         end if;
         c := c + 1;
      end loop;
   end reorder_rows;

   procedure invert
     (a        : in matrix_t;
      singular : out boolean;
      inv      : out matrix_t)
   is
      n        : constant positive := a'last (1);
      work     : matrix_t (1 .. n, 1 .. n) := a;
      row_used : used_array_t (1 .. n) := (others => false);
      col_used : used_array_t (1 .. n) := (others => false);
      step     : positive := 1;
      max_val  : big_real;
      piv_r    : positive;
      piv_c    : positive;
   begin
      set_identity (inv);
      singular := false;

      while not (step > n) and then not singular loop
         find_max_pivot (work, row_used, col_used, max_val, piv_r, piv_c);
         if max_val = zero then
            singular := true;
         else
            row_used (piv_r) := true;
            col_used (piv_c) := true;
            normalize_row (work, inv, piv_r, piv_c);
            eliminate_all_other_rows (work, inv, piv_r, piv_c);
            step := step + 1;
         end if;
      end loop;

      if not singular then
         reorder_rows (work, inv);
      end if;
   end invert;

end matrix_inverse;
