package bind_gen is
  generic (
    type t;
    function img (v : t) return string);
  constant c : natural := 3;
end;

package bind_pkg is
  function im (v : integer) return string;
end;

package body bind_pkg is
  function im (v : integer) return string is
  begin
    return integer'image (v);
  end;
end;

package bind_inst is new work.bind_gen
  generic map (t => integer, img => work.bind_pkg.im);

entity bind_sub is
  generic (package gp is new work.bind_gen generic map (<>));
end;

architecture a of bind_sub is
begin
  process
  begin
    assert gp.c = 3 severity failure;
    wait;
  end process;
end;

entity bind is
end;

architecture a of bind is
  component bind_sub is
  end component;

  for u : bind_sub use entity work.bind_sub
    generic map (gp => work.bind_inst);
begin
  u : bind_sub;
end;
