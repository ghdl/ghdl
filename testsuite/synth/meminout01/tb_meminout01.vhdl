library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_meminout01 is
end tb_meminout01;

architecture behav of tb_meminout01 is
  signal clk, en, rd : std_logic := '0';
  signal waddr, raddr : natural range 0 to 3 := 0;
  signal dout : unsigned (7 downto 0);
begin
  dut : entity work.meminout01
    port map (clk => clk, en => en, rd => rd, waddr => waddr, raddr => raddr,
              dout => dout);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end pulse;

    procedure check (addr : natural; val : unsigned (7 downto 0)) is
    begin
      raddr <= addr;
      pulse;
      wait for 1 ns;
      assert dout = val severity failure;
    end check;
  begin
    --  The word is read before the increment.
    en <= '1';
    rd <= '1';
    waddr <= 1;
    check (1, x"21");
    check (1, x"24");
    check (0, x"10");
    waddr <= 3;
    check (1, x"2a");
    check (3, x"46");
    check (2, x"32");

    --  Disabled.
    en <= '0';
    check (3, x"32");
    en <= '1';
    waddr <= 0;
    check (3, x"4c");
    check (0, x"13");
    wait;
  end process;
end behav;
