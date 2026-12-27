entity ent is
  generic (type t);
  port (i : t);
end entity ent;

architecture sim of ent is
begin
end architecture sim;

entity repro_ent is
end entity repro_ent;

architecture sim of repro_ent is
  signal s : integer range 0 to 7;
begin
  dut : entity work.ent
    generic map (t => integer range 0 to 7)
    port map (i => s);
end architecture sim;
