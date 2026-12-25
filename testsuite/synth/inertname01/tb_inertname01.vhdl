library ieee;
use ieee.std_logic_1164.all;

entity tb_inertname01 is
end tb_inertname01;

architecture behav of tb_inertname01 is
  signal v : std_logic_vector (3 downto 0) := "0110";
  signal w : std_logic_vector (7 downto 0) := "11100100";
  signal i : natural range 0 to 3;
  signal a1, a2 : std_logic;
  signal b1, b2 : std_logic_vector (1 downto 0);
  signal c1 : natural range 0 to 15;
begin
  dut : entity work.inertname01
    port map (v, w, i, a1, a2, b1, b2, c1);

  process
  begin
    for n in 0 to 1 loop
      for k in 0 to 3 loop
        i <= k;
        wait for 1 ns;
        assert a1 = v (k) severity failure;
        assert b1 = w (2 * k + 1 downto 2 * k) severity failure;
        assert c1 = 3 * k + 1 severity failure;
        assert a2 = w (2 * k) severity failure;
        assert b2 = '1' & v (k) severity failure;
      end loop;
      --  Also sensitive to the value.
      v <= not v;
      w <= not w;
      wait for 1 ns;
      assert a1 = v (3) and b1 = w (7 downto 6) severity failure;
    end loop;
    wait;
  end process;
end behav;
