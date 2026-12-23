library ieee;
use ieee.std_logic_1164.all;

entity empty1 is
  port (clk, rst, a, b, c, d : std_logic);
end;

architecture behav of empty1 is
begin
  default clock is rising_edge (clk);

  --  Sequences with an empty part.
  a1 : assert always {a; b[*0]; c} |=> {d};
  a2 : assert always {a; {b; c}[*0]; c} |=> {d};
  a3 : assert always {b[*0]; c} |=> {d};
  a4 : assert always {c; b[*0]} |=> {d};
  a5 : assert always {a} |-> {b[*0 to 0]; c};
  a6 : assert always {a} |=> {b[*0]; c};
  a7 : assert always {a; b[->0]; c} |=> {d};
  a8 : assert always {a; b[=0]; c} |=> {d};
  a9 : assert always {a; {b[*0]}[*2]; c} |=> {d};
  c1 : cover {a; b[*0]; c};

  --  Empty sequence on the left of an implication.
  a10 : assert always {b[*0]} |=> {d};

  --  A fusion with an empty sequence never matches.
  a11 : assert always {a : b[*0]} |=> {d};

  --  From a declaration.
  sequence s1 is {b[*0]};
  a12 : assert always {a; s1; c} |=> {d};
end behav;
