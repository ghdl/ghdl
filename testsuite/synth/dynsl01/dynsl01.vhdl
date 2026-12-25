library ieee;
use ieee.std_logic_1164.all;

--  Dynamic slices as actuals and as prefixes.
entity dynsl01 is
  port (v : in std_logic_vector (7 downto 0);
        w : in std_logic_vector (0 to 7);
        k : in natural range 0 to 3;
        o0, o1, o2, o3, o4, o5 : out std_logic_vector (7 downto 0));
end dynsl01;

architecture behav of dynsl01 is
  --  Use the range of the parameter.
  function rev (a : std_logic_vector) return std_logic_vector
  is
    variable r : std_logic_vector (a'reverse_range);
  begin
    for i in a'range loop
      r (i) := a (i);
    end loop;
    return r;
  end rev;

  procedure inv (variable a : inout std_logic_vector) is
  begin
    for i in a'low to a'high loop
      a (i) := not a (i);
    end loop;
  end inv;

  type mem is array (natural range <>) of std_logic_vector (1 downto 0);

  function last (m : mem) return std_logic_vector is
  begin
    return m (m'right);
  end last;
begin
  process (all)
    variable x : std_logic_vector (7 downto 0);
    variable m : mem (0 to 7);
  begin
    o0 <= rev (v (k + 3 downto k)) & rev (w (k + 1 to k + 4));

    x := v;
    inv (x (k + 2 downto k));
    o1 <= x;

    x := v;
    x (k + 3 downto k)(k + 1) := w (0);
    x (k + 4 downto k)(k + 4 downto k + 3) := w (1 to 2);
    o2 <= x;

    o3 <= (0 => v (k + 3 downto k)(k + 1),
           1 => w (k + 1 to k + 4)(4),
           others => '0');
    o4 <= x (7 downto 4) & v (k + 4 downto k)(k + 4 downto k + 1);

    for i in m'range loop
      m (i) := v (i) & w (i);
    end loop;
    o5 <= "0000" & last (m (k to k + 1)) & last (m (k + 2 to k + 4));
  end process;
end behav;
