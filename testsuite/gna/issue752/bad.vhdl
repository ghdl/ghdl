entity bad is
  generic (t : natural := 1);
end bad;

architecture behav of bad is
begin
  process
    --  Not static: the value of the generic is used.
    constant n : natural := 2 + t / 100;
    subtype pair is string (1 to n);
    type str_acc is access string;
    variable s : str_acc;
  begin
    --  All these allocations must fail.
    case t is
      when 1 => s := new pair'('a', 'b', 'c');
      when 2 => s := new pair'(2 => 'a', 3 => 'b');
      when others => s := new string'(t - 3 to n => 'a');
    end case;
    report "not detected: " & s.all;
    wait;
  end process;
end behav;
