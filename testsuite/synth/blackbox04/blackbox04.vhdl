library ieee; use ieee.std_logic_1164.all;
entity blackbox04 is
  port (i : std_logic_vector (3 downto 0); o : out std_logic_vector (3 downto 0));
end;
architecture behav of blackbox04 is
  component bbox is
    generic (depth : natural := 3; type t; function f (v : t) return t; name : string := "abc"; init : t);
    port (i : t; o : out t);
  end component;
  function inv (v : std_logic_vector (3 downto 0)) return std_logic_vector is begin return not v; end;
  subtype v4 is std_logic_vector (3 downto 0);
begin
  inst : bbox generic map (depth => 5, t => v4, f => inv, name => "xyz", init => "0110") port map (i => i, o => o);
end;
