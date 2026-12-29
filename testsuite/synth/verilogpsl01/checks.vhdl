library ieee;
use ieee.std_logic_1164.all;

entity checks is
  port (clk, clk2, en, rst, a, b : std_logic;
        o : out std_logic);
end checks;

architecture behav of checks is
  signal q : std_logic;
begin
  process (clk)
  begin
    if rising_edge (clk) then
      q <= a;
    end if;
  end process;
  o <= q;

  --  A combinational check: not clocked.
  assert (a and b) /= '1' report "both" severity error;

  p_pos : assert (always a -> next b) @ rising_edge (clk);
  p_neg : assert (always a -> next b) @ falling_edge (clk2);
  p_gate : assert (always a -> next b) @ (rising_edge (clk) and en = '1');
  p_abort : assert ((always a -> next b) abort rst) @ rising_edge (clk);
  p_sync : assert ((always a -> next b) sync_abort rst) @ rising_edge (clk);
  p_assume : assume (always {a; a} |=> {not a}) @ rising_edge (clk);
  p_restrict : restrict {rst; not rst [*]} @ rising_edge (clk);
  p_cover : cover {a; b} @ rising_edge (clk);
end behav;
