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

package body exact_congruence_diag is

   zero : constant valid_big_real := to_big_real (0);
   one  : constant valid_big_real := to_big_real (1);

   --  mccabe complexity: 3
   procedure swap_rows (r1, r2 : positive; m : in out matrix) is
      tmp : valid_big_real;
   begin
      if r1 /= r2 then
         for c in m'range (2) loop
            tmp       := m (r1, c);
            m (r1, c) := m (r2, c);
            m (r2, c) := tmp;
         end loop;
      end if;
   end swap_rows;

   --  mccabe complexity: 3
   procedure swap_cols (c1, c2 : positive; m : in out matrix) is
      tmp : valid_big_real;
   begin
      if c1 /= c2 then
         for r in m'range (1) loop
            tmp       := m (r, c1);
            m (r, c1) := m (r, c2);
            m (r, c2) := tmp;
         end loop;
      end if;
   end swap_cols;

   --  mccabe complexity: 2
   procedure add_row_mult
     (src, dst : positive; factor : valid_big_real; m : in out matrix)
   is
   begin
      for c in m'range (2) loop
         m (dst, c) := m (dst, c) + factor * m (src, c);
      end loop;
   end add_row_mult;

   --  mccabe complexity: 2
   procedure add_col_mult
     (src, dst : positive; factor : valid_big_real; m : in out matrix)
   is
   begin
      for r in m'range (1) loop
         m (r, dst) := m (r, dst) + factor * m (r, src);
      end loop;
   end add_col_mult;

   --  mccabe complexity: 4
   procedure set_identity (p : out matrix) is
   begin
      for r in p'range (1) loop
         for c in p'range (2) loop
            if r - p'first (1) = c - p'first (2) then
               p (r, c) := one;
            else
               p (r, c) := zero;
            end if;
         end loop;
      end loop;
   end set_identity;

   --  mccabe complexity: 1
   procedure symmetric_swap
     (i, j : positive; a : in out matrix; p : in out matrix)
   is
   begin
      swap_rows (i, j, a);
      swap_cols (i, j, a);
      swap_cols (i, j, p);
   end symmetric_swap;

   --  mccabe complexity: 4
   procedure find_diag_pivot
     (a     : in  matrix;
      k     : in  positive;
      last  : in  positive;
      piv   : out natural;
      found : out boolean)
   is
      i : positive := k;
   begin
      piv   := 0;
      found := false;
      while i <= last and not found loop
         if a (i, i) /= zero then
            piv   := i;
            found := true;
         end if;
         i := i + 1;
      end loop;
   end find_diag_pivot;

   --  mccabe complexity: 3
   procedure eliminate_column
     (k : positive; last : positive; a : in out matrix; p : in out matrix)
   is
      factor : valid_big_real;
   begin
      for j in k + 1 .. last loop
         if a (j, k) /= zero then
            factor := -a (j, k) / a (k, k);
            add_row_mult (k, j, factor, a);
            add_col_mult (k, j, factor, a);
            add_col_mult (k, j, factor, p);
         end if;
      end loop;
   end eliminate_column;

   --  mccabe complexity: 5
   procedure find_off_diag_pivot
     (a     : in  matrix;
      k     : in  positive;
      last  : in  positive;
      r_idx : out natural;
      c_idx : out natural;
      found : out boolean)
   is
      i : positive := k;
      j : positive;
   begin
      r_idx := 0;
      c_idx := 0;
      found := false;
      while i <= last - 1 and not found loop
         j := i + 1;
         while j <= last and not found loop
            if a (i, j) /= zero then
               r_idx := i;
               c_idx := j;
               found := true;
            end if;
            j := j + 1;
         end loop;
         i := i + 1;
      end loop;
   end find_off_diag_pivot;

   --  mccabe complexity: 2
   procedure prepare_off_diag_pivot
     (k     : in     positive;
      r_idx : in     positive;
      c_idx : in     positive;
      a     : in out matrix;
      p     : in out matrix)
   is
      adj_c : positive := c_idx;
   begin
      symmetric_swap (k, r_idx, a, p);
      if adj_c = k then
         adj_c := r_idx;
      end if;
      symmetric_swap (k + 1, adj_c, a, p);
      add_row_mult (k + 1, k, one, a);
      add_col_mult (k + 1, k, one, a);
      add_col_mult (k + 1, k, one, p);
   end prepare_off_diag_pivot;

   --  mccabe complexity: 4
   procedure diagonalize
     (a : in out matrix;
      p :    out matrix)
   is
      k      : positive := a'first (1);
      last   : constant positive := a'last (1);
      piv    : natural;
      r_idx  : natural;
      c_idx  : natural;
      found  : boolean;
      done   : boolean := false;
   begin
      set_identity (p);

      while k <= last and not done loop
         find_diag_pivot (a, k, last, piv, found);

         if found then
            symmetric_swap (k, piv, a, p);
            eliminate_column (k, last, a, p);
            k := k + 1;
         else
            find_off_diag_pivot (a, k, last, r_idx, c_idx, found);
            if found then
               prepare_off_diag_pivot (k, r_idx, c_idx, a, p);
            else
               done := true;
            end if;
         end if;
      end loop;
   end diagonalize;

end exact_congruence_diag;
