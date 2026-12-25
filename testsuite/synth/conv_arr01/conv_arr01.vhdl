library ieee; use ieee.std_logic_1164.all;
use work.conv_arr01_pkg.all;
entity conv_arr01 is
  port (a, b, c : std_logic_vector (7 downto 0);
        x, y, z : out std_logic_vector (7 downto 0));
end;

architecture behav of conv_arr01 is
  signal s1 : t1;
  signal s2, s3 : t2;
begin
  s1 <= (a, b, c);
  --  Conversion between arrays of arrays with the same element type.
  s2 <= t2 (s1);
  process (s2)
    variable v : t1;
  begin
    v := t1 (s2);
    v (1) := not v (1);
    s3 <= t2 (v);
  end process;
  x <= s3 (5);
  y <= s3 (4);
  z <= s3 (3);
end;
