--  Strong operators still pending at the end of the simulation are failures,
--  but not the weak ones.
entity psl_strong01 is
end;

architecture behav of psl_strong01 is
  signal clk : bit := '0';
  signal a : bit := '1';
  signal b, z : bit := '0';
  signal c : natural := 0;
begin
  process
  begin
    for i in 1 to 7 loop
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      c <= i;
      wait for 1 ns;
    end loop;
    wait;
  end process;

  default clock is (clk'event and clk = '1');

  s_ev : assert always (c = 3 -> eventually! (c = 9)) report "strong ev";
  s_until : assert always (c = 3 -> (a until! b)) report "strong until";
  s_until_i : assert always (c = 3 -> (a until!_ b)) report "strong until_i";
  s_before : assert always (c = 3 -> (b before! z)) report "strong before";
  s_seq : assert always ({c = 3} |=> {a[*]; b}!) report "strong seq";
  s_msg : assert always ({c = 3} |=> {a[*8]; b}!)
    report "strong msg" & natural'image (c);
  s_msgok : assert always ({c = 3} |=> {a[*2]; a}!)
    report "strong msgok" & natural'image (c);
  s_evok : assert always (c = 3 -> eventually! (c = 5)) report "strong evok";
  w_until : assert always (c = 3 -> (a until b)) report "weak until";
  w_until_i : assert always (c = 3 -> (a until_ b)) report "weak until_i";
  w_before : assert always (c = 3 -> (b before z)) report "weak before";
  w_seq : assert always ({c = 3} |=> {a[*]; b}) report "weak seq";
end;
