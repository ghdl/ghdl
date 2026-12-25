--  Generic procedure of an entity.
entity gensuspend02_ent is
  generic (procedure wr (n : natural));
end gensuspend02_ent;

architecture behav of gensuspend02_ent is
begin
  process
  begin
    for i in 1 to 3 loop
      if i /= 2 then
        wr (i);
      end if;
    end loop;
    assert now = 20 ns severity failure;
    report "end of entity";
    wait;
  end process;
end behav;

entity gensuspend02 is
end gensuspend02;

architecture behav of gensuspend02 is
  procedure pause (n : natural) is
  begin
    wait for 10 ns;
  end pause;
begin
  ent : entity work.gensuspend02_ent
    generic map (wr => pause);
end behav;
