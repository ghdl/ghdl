--  Aggregates of signals as targets: a value is out of range.
entity aggrtarg05 is
  generic (n : natural := 0);
end aggrtarg05;

architecture behav of aggrtarg05 is
  subtype small is integer range 0 to 9;
  type int_arr is array (natural range <>) of integer;
  type int_mat is array (natural range <>, natural range <>) of integer;
  type rec is record
    a : integer;
    b : int_arr (0 to 1);
  end record;
  signal s1, s2, s3, s4 : small;
  signal sl : int_arr (1 to 2);
  signal src : rec := (0, (0, 0));
  signal c1, c2, c3 : small;
begin
  (c1, (c2, c3)) <= src;

  process
    variable v : integer := 77;
  begin
    case n is
      when 0 => (s1, s2) <= int_arr'(1, v);
      when 1 => (s1, s2) <= int_arr'(v, 1) after 1 ns;
      when 2 => (s1, s2) <= int_arr'(1, 2), int_arr'(1, v) after 1 ns;
      when 3 => (s1, sl, s2) <= int_arr'(1, v, v, v);
      when 4 => ((s1, s2), (s3, s4)) <= int_mat'((1, 2), (v, 4));
      when 5 => (s1, (s2, s3)) <= rec'(1, (2, -v));
      when 6 => src <= (1, (v, 0));
      when others => (b => (s2, s3), a => s1) <= rec'(v, (1, 2));
    end case;
    wait for 5 ns;
    report "not detected";
    wait;
  end process;
end behav;
