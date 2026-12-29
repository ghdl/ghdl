entity matchbit is
end matchbit;

architecture behav of matchbit is
  signal sel : bit_vector (1 downto 0);
  signal res : natural;
begin
  process (sel)
  begin
    case? sel is
      when "10"   => res <= 1;
      when "01"   => res <= 2;
      when others => res <= 3;
    end case?;
  end process;

  process
  begin
    sel <= "10";
    wait for 1 ns;
    assert res = 1 severity failure;
    sel <= "01";
    wait for 1 ns;
    assert res = 2 severity failure;
    sel <= "11";
    wait for 1 ns;
    assert res = 3 severity failure;
    report "done";
    wait;
  end process;
end behav;
