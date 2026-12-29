library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_meminout02 is
end tb_meminout02;

architecture behav of tb_meminout02 is
  signal clk, en : std_logic := '0';
  signal waddr, raddr : natural range 0 to 3 := 0;
  signal dout : unsigned (7 downto 0);
begin
  dut : entity work.meminout02
    port map (clk => clk, en => en, waddr => waddr, raddr => raddr,
              dout => dout);

  process
    procedure pulse is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end pulse;
    variable exp : unsigned (7 downto 0);
  begin
    for i in 0 to 3 loop
      for j in 0 to 3 loop
        waddr <= i;
        raddr <= j;
        en <= '1';
        pulse;
        en <= '0';
        pulse;
        exp := x"da";
        if i = j then
          exp := x"db";
        end if;
        wait for 1 ns;
        assert dout = rotate_right (exp, 3) severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
