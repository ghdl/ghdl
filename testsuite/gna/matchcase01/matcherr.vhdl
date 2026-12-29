entity matcherr is
end matcherr;

architecture behav of matcherr is
  signal sel : natural;
begin
  process (sel)
  begin
    case? sel is
      when 0      => null;
      when others => null;
    end case?;
  end process;
end behav;
