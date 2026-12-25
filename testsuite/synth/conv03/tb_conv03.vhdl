library ieee;
use ieee.std_logic_1164.all;
use work.pkg_conv03.all;

entity tb_conv03 is
end tb_conv03;

architecture behav of tb_conv03 is
  signal i, o : rec_t;
  signal im, om : mat_t;
  signal ib, ob : bv1_t;
  signal ip, op : pos_t;
begin
  dut : entity work.conv03
    port map (i => i, im => im, ib => ib, ip => ip,
              o => o, om => om, ob => ob, op => op);

  process
    procedure check is
    begin
      wait for 1 ns;
      assert o = i severity failure;
      assert om = im severity failure;
      assert ob = ib severity failure;
      assert op = ip severity failure;
    end check;
  begin
    i <= (m => ("110", "001"), n => ((1, 2), (3, 9)), bv => "1",
          b => (others => true), ma => (others => (others => '1')),
          cv => "0110", ca => ("110", "011", "100"),
          mi => -4, mn => 1, p => 5, ne => -9, c => 'x', cc => green,
          s => one, z => 0, sf => "0111", sa => ("1000", "0110"),
          br => (('1', one), ('0', one)));
    im <= ("011", "100");
    ib <= "1";
    ip <= 14;
    check;

    i <= (m => ("001", "110"), n => ((8, 7), (0, 5)), bv => "0",
          b => (others => false), ma => (others => (others => '0')),
          cv => "1001", ca => ("001", "101", "010"),
          mi => 3, mn => 0, p => 14, ne => -2, c => blue, cc => blue,
          s => one, z => 0, sf => "1010", sa => ("0001", "1011"),
          br => (('0', one), ('1', one)));
    im <= ("101", "010");
    ib <= "0";
    ip <= 5;
    check;
    wait;
  end process;
end behav;
