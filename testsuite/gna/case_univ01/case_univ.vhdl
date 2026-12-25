--  Case expressions with overloaded or universal operands.
entity case_univ is
end case_univ;

architecture behav of case_univ is
begin
  process
    variable s : string (1 to 7);
    variable n : natural := 0;
  begin
    case s'length mod 6 is
      when 1 => n := n + 1;
      when others => null;
    end case;
    case abs s'length is
      when 7 => n := n + 1;
      when others => null;
    end case;
    case s'length + 1 is
      when 8 => n := n + 1;
      when others => null;
    end case;
    --  Used to crash.
    case (maximum (15, 3)) + 1 is
      when 16 => n := n + 1;
      when others => null;
    end case;
    case abs (minimum (15, s'length)) mod 4 is
      when 3 => n := n + 1;
      when others => null;
    end case;
    assert n = 5 severity failure;
    wait;
  end process;
end behav;
