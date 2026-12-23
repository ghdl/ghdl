library ieee;
use ieee.std_logic_1164.all;

entity next1 is
  generic (last : natural := 100);
end next1;

architecture behav of next1 is
  signal clk : std_logic := '0';
  signal cyc : natural := 0;
  signal a, b : boolean;
begin
  --  Stop after LAST clock cycles.
  process
  begin
    for i in 1 to last loop
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end loop;
    wait;
  end process;

  cyc <= cyc + 1 when rising_edge (clk);

  a <= cyc = 3;
  b <= cyc = 5 or cyc = 7;

  default clock is rising_edge (clk);

  weak1 : assert always (a -> next[2] (b));
  weak2 : assert always (a -> next (true));
  weak3 : assert always (a -> next_event (b)[2] (cyc = 7));
  weak4 : assert always (a -> next_a[1 to 3] (cyc > 3));
  weak5 : assert always (a -> next_event_a (b)[1 to 2] (cyc > 3));

  strong1 : assert always (a -> next![2] (b));
  strong2 : assert always (a -> next! (true));
  strong3 : assert always (a -> next_event! (b)[2] (cyc = 7));
  strong4 : assert always (a -> next_event! (b) (cyc = 5));
end behav;
