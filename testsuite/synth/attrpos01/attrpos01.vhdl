library ieee; use ieee.std_logic_1164.all;
entity attrpos01 is
  port (a, b : std_logic; k : natural range 2 to 3; o : out natural range 0 to 15;
        c : out std_logic; d : out bit; e : out natural range 0 to 1);
end;
architecture behav of attrpos01 is
begin
  o <= std_ulogic'pos (a) + 4 * std_ulogic'pos (b) - 8;
  c <= std_ulogic'val (k);
  d <= bit'val (k - 2);
  e <= bit'pos (to_bit (a and b));
end;
