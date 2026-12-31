library ieee;
use ieee.std_logic_1164.all;

entity edge is
end;

architecture behav of edge is
  signal clk : std_ulogic := '0';
  signal en : bit := '0';

  function rises (signal s : std_ulogic) return boolean is
  begin
    return rising_edge (s);
  end;

  signal n : natural := 0;
  signal up, down, en_up, en_down, called : natural := 0;
begin
  b1 : block (rising_edge (clk)) is
  begin
    up <= guarded n;
  end block;

  b2 : block (falling_edge (clk)) is
  begin
    down <= guarded n;
  end block;

  b3 : block (rising_edge (en)) is
  begin
    en_up <= guarded n;
  end block;

  b4 : block (falling_edge (en)) is
  begin
    en_down <= guarded n;
  end block;

  b5 : block (rises (clk)) is
  begin
    called <= guarded n;
  end block;

  process
  begin
    for i in 1 to 3 loop
      n <= i;
      wait for 1 ns;
      clk <= '1';
      en <= '1';
      wait for 1 ns;
      assert up = i and en_up = i and called = i severity failure;

      --  The guards stay true until the next event on the clocks.
      n <= 10 + i;
      wait for 1 ns;
      assert up = 10 + i and en_up = 10 + i and called = 10 + i
        severity failure;
      if i = 1 then
        assert down = 0 and en_down = 0 severity failure;
      else
        assert down = i and en_down = i severity failure;
      end if;

      clk <= '0';
      en <= '0';
      wait for 1 ns;
      assert down = 10 + i and en_down = 10 + i severity failure;

      n <= 20 + i;
      wait for 1 ns;
      assert down = 20 + i and en_down = 20 + i severity failure;
      assert up = 10 + i and en_up = 10 + i and called = 10 + i
        severity failure;
    end loop;
    report "done";
    wait;
  end process;
end;
