--  Read an element of a record in an array, with a dynamic index.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity arr05 is
  port (i : in unsigned (31 downto 0);
        k : in natural range 0 to 3;
        c : in std_logic;
        o1, o2, o3 : out unsigned (31 downto 0));
end arr05;

architecture behav of arr05 is
  type rec_t is record
    a, b : unsigned (3 downto 0);
  end record;
  type arr_t is array (0 to 3) of rec_t;

  procedure incr (x : inout unsigned) is
  begin
    x := x + 1;
  end incr;

  function to_arr (v : unsigned (31 downto 0)) return arr_t
  is
    variable res : arr_t;
  begin
    for j in res'range loop
      res (j) := (a => v (8 * j + 7 downto 8 * j + 4),
                  b => v (8 * j + 3 downto 8 * j));
    end loop;
    return res;
  end to_arr;

  function to_uns (v : arr_t) return unsigned
  is
    variable res : unsigned (31 downto 0);
  begin
    for j in v'range loop
      res (8 * j + 7 downto 8 * j) := v (j).a & v (j).b;
    end loop;
    return res;
  end to_uns;
begin
  process (all)
    variable v1, v2, v3 : arr_t;
  begin
    v1 := to_arr (i);
    v2 := v1;
    v3 := v1;
    incr (v1 (k).a);
    incr (v2 (k).b);
    v3 (k).a := x"3" when c = '1';
    v3 (k).b := x"5" when c = '0';
    o1 <= to_uns (v1);
    o2 <= to_uns (v2);
    o3 <= to_uns (v3);
  end process;
end behav;
