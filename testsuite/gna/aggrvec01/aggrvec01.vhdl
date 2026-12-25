--  Aggregates with vector elements whose length isn't static (vhdl 2008).
entity aggrvec01 is
end aggrvec01;

architecture behav of aggrvec01 is
  signal a : bit_vector (7 downto 0) := x"a5";
  signal n : integer := 2;

  function f (v : bit_vector) return bit_vector is
  begin
    return v;
  end f;
begin
  process
    variable v : bit_vector (7 downto 0);
  begin
    v := (a (n downto 0), a (4 downto 0));
    assert v = "10100101" severity failure;
    v := (a (n downto 0), a (3 downto 0), '1');
    assert v = "10101011" severity failure;
    v := (a (n downto 0), others => '1');
    assert v = "10111111" severity failure;
    v := (a (n downto 0), a (n + 2 downto 0), others => '1');
    assert v = "10100101" severity failure;
    v := (5 downto 3 => a (n downto 0), others => '0');
    assert v = "00101000" severity failure;
    v := (7 downto 0 => a (n + 5 downto 0));
    assert v = "10100101" severity failure;
    --  One non-static choice.
    v := (n + 5 downto 0 => a);
    assert v = "10100101" severity failure;
    v := (a'range => a (n + 5 downto 0));
    assert v = "10100101" severity failure;
    v := f ((n + 3 downto n => a (3 downto 0))) & "0000";
    assert v = "01010000" severity failure;
    v := f ((a (n downto 0), a (4 downto 0)));
    assert v = "10100101" severity failure;
    report "ok";
    wait;
  end process;
end behav;
