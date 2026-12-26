library ieee;
use ieee.std_logic_1164.all;

entity selmatch01 is
end selmatch01;

--  Matching selected assignments ('select?').
architecture behav of selmatch01 is
  signal sel : std_logic_vector (1 downto 0);
  signal conc, seq : natural;

  type sel_array is array (natural range <>) of std_logic_vector (1 downto 0);
  type nat_array is array (natural range <>) of natural;
  constant sels : sel_array := ("00", "01", "10", "11", "1-", "0-", "LH", "H0");
  constant exps : nat_array := (3, 2, 1, 1, 1, 2, 2, 1);
begin
  with sel select?
    conc <= 1 when "1-",
            2 when "01",
            3 when others;

  process
    variable v : natural;
  begin
    for i in sels'range loop
      sel <= sels (i);
      wait for 1 ns;

      with sel select?
        v := 1 when "1-",
             2 when "01",
             3 when others;
      with sel select?
        seq <= 1 when "1-",
               2 when "01",
               3 when others;
      wait for 1 ns;

      assert v = exps (i)
        report "variable: " & to_string (sel) severity failure;
      assert seq = exps (i)
        report "signal: " & to_string (sel) severity failure;
      assert conc = exps (i)
        report "concurrent: " & to_string (sel) severity failure;
    end loop;

    --  Without matching.
    sel <= "10";
    wait for 1 ns;
    with sel select
      v := 1 when "1-",
           2 when "01",
           3 when others;
    assert v = 3 severity failure;
    wait;
  end process;
end behav;
