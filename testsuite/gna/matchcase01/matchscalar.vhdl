library ieee;
use ieee.std_logic_1164.all;

entity matchscalar is
end matchscalar;

architecture behav of matchscalar is
  signal sel : std_ulogic;
  signal seq, conc, rng : natural;
begin
  with sel select?
    conc <= 1 when '1',
            2 when '0',
            3 when others;

  process (sel)
    variable v : natural;
  begin
    with sel select?
      v := 1 when '1',
           2 when '0',
           3 when others;
    seq <= v;

    case? sel is
      when '0' to '1' => rng <= 1;
      when others     => rng <= 2;
    end case?;
  end process;

  process
    type exp_t is array (std_ulogic) of natural;
    --  A '-' selector matches any choice, so the first one.
    constant exp : exp_t :=
      ('1' | 'H' | '-' => 1, '0' | 'L' => 2, others => 3);
  begin
    for i in std_ulogic loop
      sel <= i;
      wait for 1 ns;
      assert conc = exp (i)
        report "concurrent " & to_string (i) severity failure;
      assert seq = exp (i)
        report "variable " & to_string (i) severity failure;
      --  The range '0' to '1' covers '0', '1' and the values between them.
      if i = 'L' or i = 'H' then
        assert rng = 1 report "range " & to_string (i) severity failure;
      end if;
    end loop;
    report "done";
    wait;
  end process;
end behav;
