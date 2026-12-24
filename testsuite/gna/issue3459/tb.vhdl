library ieee;
use ieee.std_logic_1164.all;
use work.pkg.all;

--  The result of a call with only static actuals is kept.  Check it doesn't
--  change the behaviour.
entity child is
  generic (k : natural);
  port (clk : std_logic;
        m   : out std_logic_vector (k + 1 downto 0);
        r   : out rec;
        n   : out integer;
        o   : out integer);
end child;

architecture behav of child is
  constant c : num := (n => k);
  signal never : boolean := false;
begin
  --  Unconstrained result, a different one for each instance.
  m <= mask (k, k + 2) when clk = '1' else not mask (k, k + 2);

  process (clk)
    variable v : std_logic_vector (k + 1 downto 0);
    variable s : num;
  begin
    --  Never reached, so not evaluated.
    if never then
      n <= fail (k);
    end if;

    if rising_edge (clk) then
      r <= mk (k);
      n <= eval (k);

      --  Modifying the copy must not modify the result.
      v := mask (k, k + 2);
      assert v (k) = '1' and v (k + 1) = '0' severity failure;
      v := (others => 'X');
      assert mask (k, k + 2)(k) = '1' severity failure;

      --  Operator.
      s := c + num'(n => 1);
      o <= s.n;

      --  Depends on the loop.
      for i in 0 to 3 loop
        assert mask (i, 4)(i) = '1' severity failure;
        assert mk (i).a = i severity failure;
      end loop;
    end if;
  end process;
end behav;

library ieee;
use ieee.std_logic_1164.all;
use work.pkg.all;

entity tb is
end tb;

architecture behav of tb is
  signal clk : std_logic := '0';
  signal bit0 : std_logic := '0';

  type rec_arr is array (natural range <>) of rec;
  signal r : rec_arr (0 to 2);
  type int_arr is array (natural range <>) of integer;
  signal n, o : int_arr (0 to 2);

  --  Suspendable procedure.
  procedure tick (signal clk : out std_logic;
                  count : natural; m : std_logic_vector) is
  begin
    for i in 1 to count loop
      wait for 5 ns;
      clk <= '1';
      wait for 5 ns;
      clk <= '0';
    end loop;
    assert m = "0010" severity failure;
  end tick;
begin
  g : for i in 0 to 2 generate
    signal m : std_logic_vector (i + 1 downto 0);
  begin
    c : entity work.child
      generic map (k => i) port map (clk, m, r (i), n (i), o (i));

    process
    begin
      wait for 7 ns;
      assert m = mask (i, i + 2) severity failure;
      wait for 5 ns;
      assert m = not mask (i, i + 2) severity failure;
      wait;
    end process;
  end generate;

  process
  begin
    for j in 1 to 3 loop
      tick (clk, 2, mask (1, 4));
      for i in 0 to 2 loop
        assert r (i).a = i and r (i).v = mask (i, 4) severity failure;
        assert n (i) = i * 10 severity failure;
        assert o (i) = i + 1 severity failure;
      end loop;

      --  Default value which is not static.
      assert since = now severity failure;

      --  Individual association with a signal.
      bit0 <= '1';
      wait for 0 ns;
      assert sum (v (1) => '1', v (0) => bit0) = 2 severity failure;
      bit0 <= '0';
      wait for 0 ns;
      assert sum (v (1) => '1', v (0) => bit0) = 1 severity failure;
    end loop;
    report "done";
    wait;
  end process;
end behav;
