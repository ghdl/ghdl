entity tb_abs01 is
end entity;

architecture behav of tb_abs01 is
  signal a, b, dist : integer range 0 to 639 := 0;
  signal s : integer range -128 to 127 := 0;
  signal mag : integer range 0 to 128;
  signal level : integer range 0 to 255;
begin
  dut : entity work.abs01 port map (a, b, s, dist, mag, level);

  process
    procedure check (va, vb, vs, vdist, vmag, vlevel : integer) is
    begin
      a <= va;
      b <= vb;
      s <= vs;
      wait for 1 ns;
      assert dist = vdist severity failure;
      assert mag = vmag severity failure;
      assert level = vlevel severity failure;
    end procedure;
  begin
    check (0, 0, 0, 0, 0, 0);
    check (100, 130, 5, 30, 5, 100);
    check (130, 100, -5, 30, 5, 130);
    check (0, 639, 127, 639, 127, 0);
    check (639, 0, -127, 639, 127, 127);
    check (255, 256, -128, 1, 128, 255);
    wait;
  end process;
end architecture;
