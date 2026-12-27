library ieee;
use ieee.std_logic_1164.all;

entity tb_rompart01 is
end;

architecture behav of tb_rompart01 is
  signal i : natural range 0 to 2;
  signal o, p : std_logic_vector (2 downto 0);
begin
  dut : entity work.rompart01
    port map (i, o, p);

  process
    type words is array (0 to 2) of std_logic_vector (2 downto 0);
    constant eo : words := ("011", "100", "101");
    constant ep : words := ("010", "011", "100");
  begin
    for k in 0 to 2 loop
      i <= k;
      wait for 1 ns;
      assert o = eo (k) report "o" severity failure;
      assert p = ep (k) report "p" severity failure;
    end loop;
    wait;
  end process;
end;
