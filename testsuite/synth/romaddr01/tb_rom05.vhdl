library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_rom05 is
end tb_rom05;

architecture behav of tb_rom05 is
  signal clk, we : std_logic := '0';
  signal a : natural range 0 to 3;
  signal d, q, r : std_logic_vector (7 downto 0);
  signal s : std_logic_vector (0 downto 0);
  type mem_t is array (natural range <>) of std_logic_vector (7 downto 0);
  constant res : mem_t := (x"12", x"9a", x"c4", x"3f");
begin
  dut: entity work.rom05
    port map (clk, we, a, d, q, r, s);

  process
  begin
    we <= '1';
    for i in 0 to 3 loop
      a <= i;
      d <= std_logic_vector (to_unsigned (i * 50 + 3, 8));
      wait for 1 ns;
      assert q = res (i) severity failure;
      assert (s = "1") = (i = 1 or i = 2) severity failure;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end loop;
    we <= '0';
    for i in 3 downto 0 loop
      a <= i;
      wait for 1 ns;
      assert to_integer (unsigned (r)) = i * 50 + 3 severity failure;
    end loop;
    wait;
  end process;
end behav;
