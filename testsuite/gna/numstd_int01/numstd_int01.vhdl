--  Division, rem and mod of a vector and an integer that doesn't fit in the
--  vector: same result during elaboration and during simulation.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity numstd_int01 is
end numstd_int01;

architecture behav of numstd_int01 is
  type int_arr is array (natural range <>) of integer;

  function compute return int_arr
  is
    variable res : int_arr (1 to 7000) := (others => 9999);
    variable n : natural := 0;
    variable u : unsigned (2 downto 0);
    variable s : signed (2 downto 0);

    procedure add (v : unsigned) is
    begin
      n := n + 1;
      res (n) := v'length * 100 + to_integer (v);
    end add;

    procedure add (v : signed) is
    begin
      n := n + 1;
      res (n) := v'length * 100 + to_integer (v);
    end add;
  begin
    for i in 0 to 7 loop
      u := to_unsigned (i, 3);
      for j in 0 to 35 loop
        if j /= 0 then
          add (u / j);
          add (u rem j);
          add (u mod j);
        end if;
        if i /= 0 then
          add (j / u);
          if j <= 7 then
            add (j rem u);
          end if;
          add (j mod u);
        end if;
      end loop;
    end loop;
    for i in integer range -4 to 3 loop
      s := to_signed (i, 3);
      for j in integer range -18 to 18 loop
        if j /= 0 then
          add (s / j);
          add (s rem j);
          add (s mod j);
        end if;
        if i /= 0 then
          add (j / s);
          add (j rem s);
          add (j mod s);
        end if;
      end loop;
    end loop;
    return res (1 to n);
  end compute;

  --  Evaluated during elaboration.
  constant c : int_arr := compute;

  constant q1 : unsigned (2 downto 0) := 35 / to_unsigned (7, 3);
  constant r1 : unsigned (2 downto 0) := 35 mod to_unsigned (6, 3);
  constant q2 : unsigned (2 downto 0) := to_unsigned (7, 3) / 9;
  constant r2 : unsigned (2 downto 0) := to_unsigned (7, 3) mod 9;
  constant q3 : signed (2 downto 0) := 12 / to_signed (-4, 3);
  constant r3 : signed (2 downto 0) := to_signed (-4, 3) rem 9;
begin
  process
    variable v : int_arr (c'range);
  begin
    assert q1 = 5 and r1 = 5 severity failure;
    assert q2 = 0 and r2 = 7 severity failure;
    assert q3 = -3 and r3 = -4 severity failure;
    v := compute;
    for i in v'range loop
      assert v (i) = c (i)
        report integer'image (i) & ": " & integer'image (v (i))
        & " /= " & integer'image (c (i)) severity failure;
    end loop;
    wait;
  end process;
end behav;
