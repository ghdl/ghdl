entity tb_banks is
end tb_banks;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_banks is
  signal clk, we : std_logic := '0';
  signal sel : unsigned (1 downto 0);
  signal waddr, raddr : unsigned (5 downto 0);
  signal din : std_logic_vector (7 downto 0);
  signal q : std_logic_vector (31 downto 0);
begin
  dut : entity work.banks
    port map (clk, we, sel, waddr, din, raddr, q);

  process
    procedure tick is
    begin
      clk <= '0';
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
    end tick;
  begin
    we <= '1';
    raddr <= (others => '0');
    for b in 0 to 3 loop
      for a in 0 to 63 loop
        sel <= to_unsigned (b, 2);
        waddr <= to_unsigned (a, 6);
        din <= std_logic_vector (to_unsigned (b * 64 + a, 8));
        tick;
      end loop;
    end loop;
    we <= '0';
    din <= x"ff";
    for a in 0 to 63 loop
      raddr <= to_unsigned (a, 6);
      tick;
      for b in 0 to 3 loop
        assert q (8 * b + 7 downto 8 * b)
          = std_logic_vector (to_unsigned (b * 64 + a, 8)) severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
