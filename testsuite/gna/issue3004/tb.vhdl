entity tb is
end tb;

architecture behav of tb is
  signal gv : work.ginst.vec_t;
  signal gs : work.ginst.small_t;
  signal gr : work.ginst.rec_t;
  signal gm : work.ginst.mat_t;
  signal ir : work.pkginst.i7.rec_t;
  signal iv : work.pkginst.i7.vec_t;
  signal pr : work.pkginst.plain.rec_t;
begin
  --  Two instances with different sizes.
  e3 : entity work.ent generic map (g => 3);
  e4 : entity work.ent generic map (g => 4);

  gv <= (others => '1') after 1 ns;
  gs <= 2 after 1 ns;
end behav;
