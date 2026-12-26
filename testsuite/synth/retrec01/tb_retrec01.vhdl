library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_retrec01 is
end;

architecture behav of tb_retrec01 is
  signal x : std_logic_vector (4 downto 0);
  signal ones : natural range 0 to 5;
  signal any : std_logic;
  signal first : natural range 0 to 5;
begin
  dut : entity work.retrec01
    port map (x, ones, any, first);

  process
    variable n, f : natural;
  begin
    for i in 0 to 31 loop
      x <= std_logic_vector (to_unsigned (i, 5));
      wait for 1 ns;
      n := 0;
      f := 5;
      --  Leftmost is bit 4.
      for k in x'range loop
        if x (k) = '1' then
          n := n + 1;
          if f = 5 then
            f := 4 - k;
          end if;
        end if;
      end loop;
      assert ones = n report "count" severity failure;
      assert (any = '1') = (i /= 0) report "reduce" severity failure;
      assert first = f report "search" severity failure;
    end loop;
    wait;
  end process;
end;
