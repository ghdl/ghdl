entity adder is
  generic (type t; function "+" (a, b : t) return t; function "-" (a, b : t) return t is <>);
  port (i : in t; o, z : out t);
end adder;
architecture a of adder is
begin
  o <= i + i;
  z <= i - i;
end a;
entity op is end op;
architecture a of op is
  type rec is record x, y : integer; end record;
  function "+" (a, b : rec) return rec is begin return (a.x + b.x, a.y + b.y); end "+";
  function "-" (a, b : rec) return rec is begin return (a.x - b.x, a.y - b.y); end "-";
  component adder is
    generic (type t; function "+" (a, b : t) return t);
    port (i : in t; o, z : out t);
  end component;
  signal i, o, z, o2, z2 : rec := (3, 4);
begin
  u : adder generic map (t => rec, "+" => "+") port map (i, o, z);
  u2 : entity work.adder generic map (t => rec, "+" => "+", "-" => "-") port map (i, o2, z2);
  process begin
    wait for 1 ns;
    assert o = (6, 8) and z = (0, 0) and o2 = o and z2 = z severity failure;
    report "op ok";
    wait;
  end process;
end a;
