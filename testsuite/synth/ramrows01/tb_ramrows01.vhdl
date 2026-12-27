library ieee;
use ieee.std_logic_1164.all;

entity tb_ramrows01 is
end;

architecture behav of tb_ramrows01 is
  signal clk_a, clk_b, we_a, we_b : std_logic := '0';
  signal addr_a, addr_b : natural range 0 to 7 := 0;
  signal d_a, d_b, q : std_logic_vector (15 downto 0) := (others => '0');
begin
  dut : entity work.ramrows01
    port map (clk_a, clk_b, we_a, we_b, addr_a, addr_b, d_a, d_b, q);

  process
    procedure pulse (signal clk : out std_logic) is
    begin
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
    end pulse;
  begin
    for i in 0 to 7 loop
      addr_a <= i;
      pulse (clk_a);
      assert q = x"12ab" severity failure;
    end loop;

    we_b <= '1';
    addr_b <= 3;
    d_b <= x"5555";
    pulse (clk_b);
    we_a <= '1';
    addr_a <= 3;
    d_a <= x"0f0f";
    pulse (clk_a);
    assert q = x"12ab" severity failure;
    wait;
  end process;
end;
