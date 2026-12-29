entity rangechoice01 is
  generic (rows : positive := 2);
end rangechoice01;

architecture behav of rangechoice01 is
  type board_t is array (0 to rows - 1, 0 to 2) of bit;
  type image_t is array (natural range <>, natural range <>) of bit;
begin
  process
    variable b : board_t;
    variable m : image_t (0 to rows - 1, 3 downto 0);
  begin
    b := (b'range => (others => '1'));
    m := (m'range => (others => '1'));
    for i in b'range (1) loop
      for j in b'range (2) loop
        assert b (i, j) = '1' severity failure;
      end loop;
    end loop;
    assert m (rows - 1, 0) = '1' severity failure;
    report "done";
    wait;
  end process;
end behav;
