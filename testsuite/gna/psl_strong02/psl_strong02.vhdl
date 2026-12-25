--  All the obligations are fulfilled at the last clock edge, except the one of
--  f_seq, which starts after it.
entity psl_strong02 is
end;

architecture behav of psl_strong02 is
  signal clk : bit := '0';
  signal a, b : bit := '0';
begin
  process
  begin
    for i in 1 to 6 loop
      a <= '1';
      if i = 3 or i = 6 then
        b <= '1';
      else
        b <= '0';
      end if;
      wait for 1 ns;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
    end loop;
    a <= '0';
    b <= '0';
    wait for 1 ns;
    wait;
  end process;

  default clock is (clk'event and clk = '1');

  s_ev    : assert always (eventually! b) report "strong ev";
  s_until : assert always (a until! b) report "strong until";
  s_seq   : assert always {a[*]; b}! report "strong seq";
  f_seq   : assert always ({b} |=> {a[*]; b}!) report "strong imp";
end;
