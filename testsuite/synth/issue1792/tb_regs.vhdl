library ieee;
use ieee.std_logic_1164.all;

entity tb_regs is
end tb_regs;

architecture behav of tb_regs is
  signal clk, sel : std_logic;
  signal inp : std_logic_vector (31 downto 0);
  signal o1 : std_logic_vector (15 downto 0);
  signal o2 : std_logic_vector (3 downto 0);
begin
  dut : entity work.regs
    port map (clk, sel, inp, o1, o2);

  process
    procedure pulse is
    begin
      clk <= '0';
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
    end pulse;
  begin
    inp <= x"d4_a5_36_c8";
    sel <= '0';
    pulse;
    assert o1 = x"6c_a5" severity failure;
    --  31-30, 3, 28
    assert o2 = "1111" severity failure;

    sel <= '1';
    pulse;
    assert o1 = x"6c_a5" severity failure;
    --  31-30, 3, 1
    assert o2 = "1110" severity failure;

    inp <= x"70_12_f0_42";
    pulse;
    assert o1 = x"04_12" severity failure;
    assert o2 = "0101" severity failure;
    wait;
  end process;
end behav;
