library ieee;
use ieee.std_logic_1164.all;

entity tb_dynext01 is
end;

architecture behav of tb_dynext01 is
  signal i, a, b, o, p : std_logic_vector (2 downto 0);
begin
  dut : entity work.dynext01
    port map (i, a, b, o, p);

  process
  begin
    i <= "000";
    a <= "101";
    b <= "010";
    wait for 1 ns;
    assert o = "101" and p = "010" severity failure;
    i <= "110";
    a <= "011";
    b <= "100";
    wait for 1 ns;
    assert o = "011" and p = "100" severity failure;
    wait;
  end process;
end;
