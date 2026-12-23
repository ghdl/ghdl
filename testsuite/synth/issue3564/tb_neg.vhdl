entity tb_neg is
end tb_neg;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_neg is
  constant w : positive := 40;
  signal a, add1, add2, sub1, min : signed(w - 1 downto 0);
  signal eq, lt : std_logic;
begin
  dut: entity work.neg
    port map (a, add1, add2, sub1, min, eq, lt);

  process
    procedure check (v : signed(w - 1 downto 0)) is
      constant m5 : signed(w - 1 downto 0) := to_signed (-5, w);
    begin
      a <= v;
      wait for 1 ns;
      assert add1 = v + m5 severity failure;
      assert add2 = v + m5 severity failure;
      assert sub1 = v - m5 severity failure;
      assert min = v - signed'(x"0080000000") severity failure;
      assert (eq = '1') = (v = m5) severity failure;
      assert (lt = '1') = (v < m5) severity failure;
    end check;
  begin
    for i in -20 to 20 loop
      check (to_signed (i, w));
    end loop;
    check (x"7fffffffff");
    check (x"8000000000");
    check (x"00fffffffb");
    check (x"fffffffffb");
    wait;
  end process;
end behav;
