--  The value of a port of mode OUT is its driving value, even if the actual
--  has other sources (LRM08 14.7.3.3).
library ieee; use ieee.std_logic_1164.all;
entity outread01_drv is
  generic (v : std_logic);
  port (q : out std_logic; r : out std_logic);
end;
architecture a of outread01_drv is
begin
  q <= v;
  r <= q;
end;

library ieee; use ieee.std_logic_1164.all;
entity outread01 is
end;
architecture a of outread01 is
  signal b, r1, r2 : std_logic;
begin
  u1 : entity work.outread01_drv generic map ('Z') port map (b, r1);
  u2 : entity work.outread01_drv generic map ('1') port map (b, r2);

  process
  begin
    wait for 1 ns;
    assert b = '1' severity failure;
    assert r1 = 'Z' report std_logic'image (r1) severity failure;
    assert r2 = '1' severity failure;
    wait;
  end process;
end;
