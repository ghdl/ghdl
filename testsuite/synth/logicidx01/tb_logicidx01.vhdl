library ieee;
use ieee.std_logic_1164.all;

entity tb_logicidx01 is
end tb_logicidx01;

architecture behav of tb_logicidx01 is
  signal a, b, d, x, z : std_logic := '0';
  signal y, w : std_logic_vector (1 downto 0);
begin
  dut : entity work.logicidx01
    port map (a, b, d, x, z, y, w);

  process
    variable exp : std_logic_vector (1 downto 0);
  begin
    for ia in std_ulogic range '0' to '1' loop
      for ib in std_ulogic range '0' to '1' loop
        for id in std_ulogic range '0' to '1' loop
          a <= ia;
          b <= ib;
          d <= id;
          wait for 1 ns;
          assert x = not ia severity failure;
          assert z = (ia xor ib) severity failure;
          assert y = (not ia) & ia severity failure;
          exp := (id and ia) & (id and not ia);
          assert w = exp severity failure;
        end loop;
      end loop;
    end loop;
    wait;
  end process;
end behav;
