library ieee;
use ieee.std_logic_1164.all;

entity func2_sub is
  port (clk : std_logic; v : std_logic_vector; v_ref : std_logic_vector);
begin
  default clock is rising_edge (clk);

  ent1 : assert always (now > 40 ns -> prev (v) = v_ref);
end func2_sub;

architecture behav of func2_sub is
  default clock is rising_edge (clk);
begin
  --  Bounds of V are not known by the type.
  unc1 : assert always (now > 40 ns -> prev (v) = v_ref);
  unc2 : assert always (now > 40 ns -> (stable (v) -> v = v_ref));
  unc3 : assert always (now > 40 ns -> prev (v (v'left)) = v_ref (v_ref'left));
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity func2 is
end func2;

architecture behav of func2 is
  signal clk, clk2 : std_logic := '0';
  signal d : std_logic := '0';
  signal v : std_logic_vector (7 downto 0) := x"5a";
  alias hi : std_logic_vector (3 downto 0) is v (7 downto 4);
  signal d_p, d_c2 : std_logic;
  signal v_p : std_logic_vector (7 downto 0);
begin
  clk <= not clk after 5 ns when now < 900 ns;
  clk2 <= not clk2 after 11 ns when now < 900 ns;
  d <= not d after 17 ns when now < 900 ns;
  v <= v (6 downto 0) & (v (7) xor d) after 13 ns when now < 900 ns;

  d_p <= d when rising_edge (clk);
  v_p <= v when rising_edge (clk);
  d_c2 <= d when rising_edge (clk2);

  sub1 : entity work.func2_sub port map (clk, v, v_p);
  sub2 : entity work.func2_sub port map (clk, hi, v_p (7 downto 4));

  default clock is rising_edge (clk);

  --  Same property for several directives.
  property p1 is always (now > 40 ns -> prev (d) = d_p);
  sequence s1 is {rose (d)};

  gen : for i in 0 to 1 generate
    gen1 : assert p1;
    gen2 : assert always s1 |-> {d_p = '0'};
  end generate;
  shared1 : assert p1;
  shared2 : cover {s1; stable (d)};

  alias1 : assert always (now > 40 ns -> prev (hi) = v_p (7 downto 4));

  --  Explicit clock for the function.
  clk1 : assert always (now > 40 ns -> prev (d, 1, clk2) = d_c2);

  --  Without always: only checked on the first cycle.
  first1 : assert not fell (d);
end behav;
