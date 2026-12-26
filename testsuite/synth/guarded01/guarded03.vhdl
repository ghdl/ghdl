--  Guard signal without guarded assignments.
entity guarded03 is
  port (clk, en, d : bit;
        r, s : out bit;
        t : out bit := '0');
end guarded03;

architecture behav of guarded03 is
begin
  b : block (en = '1')
  begin
    r <= d when guard else '0';

    b2 : block (not guard and d = '1')
      signal g : boolean;
    begin
      g <= guard;
      s <= '1' when g else '0';

      process (clk)
      begin
        if clk'event and clk = '1' then
          if guard then
            t <= not t;
          end if;
        end if;
      end process;
    end block b2;
  end block b;
end behav;
