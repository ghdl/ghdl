library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity loopexit01 is
  port (x, y : in std_logic_vector (7 downto 0);
        a, b, c : out std_logic_vector (7 downto 0));
end;

--  Exit and next statements which leave several loops, while the loop between
--  them has none of its own.
architecture behav of loopexit01 is
begin
  process (x, y)
    variable n : unsigned (7 downto 0);
  begin
    n := x"00";
    l1 : for i in 0 to 2 loop
      l2 : for j in 0 to 2 loop
        l3 : for k in 0 to 2 loop
          exit l1 when x (i * 3) = '1' and y (k) = '1';
          n := n + 1;
        end loop;
        n := n + 16;
      end loop;
    end loop;
    a <= std_logic_vector (n);
  end process;

  process (x, y)
    variable n : unsigned (7 downto 0);
  begin
    n := x"00";
    l1 : for i in 0 to 2 loop
      if y (i) = '0' then
        l2 : for j in 0 to 1 loop
          l3 : for k in 0 to 3 loop
            next l1 when x (j * 4 + k) = '1';
            n := n + 1;
          end loop;
        end loop;
      end if;
      n := n + 32;
    end loop;
    b <= std_logic_vector (n);
  end process;

  process (x, y)
    variable n : unsigned (7 downto 0);
  begin
    n := x"00";
    l1 : for i in 0 to 1 loop
      next l1 when y (i) = '1';
      l2 : for j in 0 to 1 loop
        l3 : for k in 0 to 1 loop
          l4 : for m in 0 to 1 loop
            next l2 when x (j * 4 + k * 2 + m) = '1';
            n := n + 1;
          end loop;
          n := n + 4;
        end loop;
      end loop;
      n := n + 32;
    end loop;
    c <= std_logic_vector (n);
  end process;
end;
