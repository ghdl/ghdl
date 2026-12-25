--  Report statements with severity error or failure are assertions.
entity report02 is
  port (clk : in bit; c : in natural range 0 to 7; o : out bit);
end;

architecture a of report02 is
  function f (n : natural) return bit is
  begin
    if n = 3 then
      report "in f" severity error;
    end if;
    return '1';
  end f;
begin
  process (clk) begin
    if clk'event and clk = '1' then
      if c = 5 then
        report "clocked" severity failure;
      end if;
      if c = 1 then
        l_note : report "not an assertion";
      elsif c = 2 then
        l_warn : report "neither" severity warning;
      end if;
      o <= f (c);
    end if;
  end process;

  comb : process (all) begin
    case c is
      when 0 to 5 => null;
      when 6 => l_comb : report "comb " & integer'image (c) severity error;
      when others => null;
    end case;
  end process;
end;
