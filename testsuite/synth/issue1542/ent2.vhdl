entity ent1 is
    port (
        -- can be bit or other unresolved type
        o: out bit
    );
end entity;

architecture arch of ent1 is
begin
    o <= '1';
end architecture;

entity ent2 is
    port (
        o: out bit
    );
end entity;

architecture arch of ent2 is
begin
    inst1: entity work.ent1
    port map (o => o);

    inst2: entity work.ent1
    port map (o => o);
end architecture;
