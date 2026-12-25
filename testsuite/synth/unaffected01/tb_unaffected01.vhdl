library ieee; use ieee.std_logic_1164.all; use ieee.numeric_std.all;
entity tb_unaffected01 is end;
architecture behav of tb_unaffected01 is
  signal clk, en : std_logic := '0'; signal s : std_logic_vector (1 downto 0);
  signal a, b, q1, q2, q3, q4 : std_logic_vector (3 downto 0);
begin
  dut : entity work.unaffected01 port map (clk, en, s, a, b, q1, q2, q3, q4);
  process
    variable v : unsigned (10 downto 0);
    variable e1, e2, e3, e4 : std_logic_vector (3 downto 0) := "UUUU";
    variable known1, known4 : boolean := false;
  begin
    for i in 0 to 2047 loop
      v := to_unsigned ((i * 1021 + 5) mod 2048, 11);
      a <= std_logic_vector (v (3 downto 0)); b <= std_logic_vector (v (7 downto 4));
      s <= std_logic_vector (v (9 downto 8)); en <= v (10);
      wait for 1 ns;
      e2 := not a;
      case s is
        when "00" => e1 := a; e2 := a; known1 := true;
        when "01" => e1 := b; known1 := true;
        when "11" => e2 := b;
        when others => null;
      end case;
      e3 := a;
      if en = '1' then e3 (2 downto 1) := b (1 downto 0); elsif s /= "00" then e3 (2 downto 1) := "11"; end if;
      if en = '1' then e4 := a xor b; known4 := true; end if;
      assert q2 = e2 severity failure;
      clk <= '1'; wait for 1 ns;
      assert not known1 or q1 = e1 severity failure;
      assert q3 = e3 severity failure;
      assert not known4 or q4 = e4 severity failure;
      clk <= '0'; wait for 1 ns;
    end loop;
    wait;
  end process;
end;
