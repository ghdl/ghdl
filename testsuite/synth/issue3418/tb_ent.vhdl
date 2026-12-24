entity tb_ent is
end tb_ent;

library ieee;
use ieee.std_logic_1164.all;
use work.pkg.all;

architecture behav of tb_ent is
  signal en : std_logic;
  signal io : rec;
  signal arr : vec_array (0 to 1);
  signal q, q2 : std_logic_vector (3 downto 0);
  signal q3 : std_logic_vector (1 downto 0);
begin
  dut : entity work.ent port map (en, io, arr, q, q2, q3);

  process
  begin
    io <= (a => (others => "ZZZZ"), p => (others => ('Z', "ZZ")),
           s => 'Z', v => "ZZZ");
    arr <= (others => "ZZZZ");
    en <= '1';
    wait for 1 ns;
    assert io.a = ("1010", "0100") severity failure;
    assert io.p(0) = ('1', "01") severity failure;
    assert io.p(1) = ('0', "10") severity failure;
    assert io.s = '1' and io.v = "110" severity failure;
    assert arr = ("0010", "0111") severity failure;
    assert q = "0100" and q2 = "0010" and q3 = "10" severity failure;

    en <= '0';
    io.a <= ("0001", "1011");
    io.p(1) <= ('1', "01");
    arr <= ("1000", "0110");
    wait for 1 ns;
    assert io.a = ("0001", "1011") severity failure;
    assert q = "1011" and q2 = "1000" and q3 = "01" severity failure;
    wait;
  end process;
end behav;
