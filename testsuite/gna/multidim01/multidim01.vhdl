--  Arrays with several dimensions whose element width is not locally static:
--  the elements must not take the range of a dimension.

entity multidim01 is
  generic (width : positive := 4);
end entity;

architecture behav of multidim01 is
  type grid_t is array (natural range <>, natural range <>) of bit_vector;
  type cube_t is array (natural range <>, natural range <>, natural range <>)
    of bit_vector;

  signal s : grid_t (1 to 2, 0 to 2)(width - 1 downto 0);
  constant ones : bit_vector (width - 1 downto 0) := (others => '1');
begin
  process
    variable v : grid_t (1 to 2, 0 to 6)(width - 1 downto 0);
    variable c : cube_t (1 to 2, 1 to 3, 20 to 29)(width - 1 downto 0);

    type grid_acc is access grid_t;
    variable a : grid_acc;
  begin
    assert v (1, 0)'length = width severity failure;
    assert v (2, 6)'left = width - 1 severity failure;
    assert c (2, 3, 29)'length = width severity failure;
    assert s (2, 2)'length = width severity failure;

    v (2, 6) := ones;
    assert v (2, 6) = "1111" and v (2, 5) = "0000" severity failure;

    v := (others => (others => ones));
    assert v (1, 0) = "1111" and v (2, 6) = "1111" severity failure;

    c := (others => (others => (others => ones)));
    assert c (1, 1, 20) = "1111" and c (2, 3, 29) = "1111" severity failure;

    s <= (others => (others => ones));
    wait for 1 ns;
    assert s (1, 0) = "1111" and s (2, 2) = "1111" severity failure;

    a := new grid_t (0 to 1, 0 to 2)(width - 1 downto 0);
    a (1, 2) := ones;
    assert a (1, 2)'length = width and a (1, 2) = "1111" severity failure;

    report "done";
    wait;
  end process;
end architecture;
