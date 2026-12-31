--  Guards referring to objects of generate bodies, nested blocks and
--  instances.
library ieee;
use ieee.std_logic_1164.all;

entity sub is
  generic (sel : natural);
  port (clk : std_ulogic; d : natural; q : out natural);
end;

architecture behav of sub is
  signal en : boolean := false;
begin
  en <= sel = 1;

  b : block (rising_edge (clk) and en) is
  begin
    q <= guarded d;
  end block;
end;

library ieee;
use ieee.std_logic_1164.all;

entity nest is
end;

architecture behav of nest is
  signal clk : std_ulogic := '0';
  signal n : natural := 0;

  type nat_vec is array (natural range <>) of natural;
  signal g_q, i_q : nat_vec (0 to 1) := (others => 0);
  signal deep : natural := 0;
begin
  g : for i in 0 to 1 generate
    signal en : boolean := false;
  begin
    en <= i = 1;

    outer : block is
      signal s : std_ulogic;
    begin
      s <= clk;

      b : block (rising_edge (s) and en) is
      begin
        g_q (i) <= guarded n;
      end block;
    end block;

    inst : entity work.sub
      generic map (sel => i)
      port map (clk => clk, d => n, q => i_q (i));
  end generate;

  o : block is
    signal lim : natural := 5;
  begin
    i : block is
    begin
      b : block (rising_edge (clk) and n < lim) is
      begin
        deep <= guarded n;
      end block;
    end block;
  end block;

  process
  begin
    n <= 3;
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    assert g_q = (0, 3) and i_q = (0, 3) and deep = 3 severity failure;
    clk <= '0';
    wait for 1 ns;
    n <= 7;
    wait for 1 ns;
    clk <= '1';
    wait for 1 ns;
    assert g_q = (0, 7) and i_q = (0, 7) and deep = 3 severity failure;
    report "done";
    wait;
  end process;
end;
