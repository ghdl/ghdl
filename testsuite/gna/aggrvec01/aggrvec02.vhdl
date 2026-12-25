--  The length and the direction must be checked: one error per value of K.
entity aggrvec02 is
  generic (k : natural := 0);
end aggrvec02;

architecture behav of aggrvec02 is
  signal a : bit_vector (7 downto 0) := x"a5";
  signal n : integer := 2;
begin
  process
    variable v : bit_vector (7 downto 0);
  begin
    case k is
      when 0 =>
        v := (a (n downto 0), a (4 downto 0));
      when 1 =>
        --  Too short.
        v := (a (n downto 0), a (3 downto 0));
      when 2 =>
        --  Too long.
        v := (a (n downto 0), a (5 downto 0));
      when 3 =>
        v := ('0', a (n + 5 downto 0), others => '1');
      when 4 =>
        --  Not the length of the choice.
        v := (5 downto 4 => a (n downto 0), others => '0');
      when 5 =>
        v := (n + 5 downto 0 => a (6 downto 0));
      when 6 =>
        --  Not the direction of the target.
        v := (3 to 5 => a (2 downto 0), others => '1');
      when 7 =>
        v := (0 to 7 => a);
      when 8 =>
        --  Null choices.
        v := (7 to 4 => a (n downto 0), others => '1');
      when 9 =>
        v := (4 downto 7 => a (3 downto 0), others => '1');
      when others =>
        null;
    end case;
    wait;
  end process;
end behav;
