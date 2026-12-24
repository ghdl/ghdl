entity sub_pkg is
  generic (package gp is new work.gen generic map (<>));
  port (clk : bit; d : gp.t; q : out gp.t);
end;

architecture behav of sub_pkg is
begin
  process (clk)
    variable v : gp.t;
  begin
    if clk'event and clk = '1' then
      v := d;
      gp.inc (v => v);
      q <= v;
    end if;
  end process;
end;

use work.impl.all;

entity ent_pkg is
  port (clk : bit; d : my_t; q : out my_t);
end;

architecture behav of ent_pkg is
begin
  u : entity work.sub_pkg
    generic map (gp => work.inst.g1)
    port map (clk, d, q);
end;
