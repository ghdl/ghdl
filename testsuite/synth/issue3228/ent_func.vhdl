entity sub_func is
  generic (type t; function f (x, y : t) return t; w : natural := 1);
  port (a, b : t; o : out t);
end;
architecture a of sub_func is
begin
  o <= f (y => b, x => a);
end;
entity ent_func is port (a, b : bit; o1, o2, o3 : out bit; v, w : bit_vector (3 downto 0); vo : out bit_vector (3 downto 0)); end;
architecture a of ent_func is
  function fa (l, r : bit) return bit is begin return l and not r; end;
  function fo (l, r : bit) return bit is begin return l or not r; end;
  function fv (l, r : bit_vector) return bit_vector is begin return l xor r; end;
begin
  u1 : entity work.sub_func generic map (t => bit, f => fa) port map (a, b, o1);
  u2 : entity work.sub_func generic map (t => bit, f => fo) port map (a, b, o2);
  u3 : entity work.sub_func generic map (t => bit, f => fa) port map (a, b, o3);
  u4 : entity work.sub_func generic map (t => bit_vector (3 downto 0), f => fv) port map (v, w, vo);
end;
