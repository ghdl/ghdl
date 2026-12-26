entity caseexpr is
  generic (h : integer := 9);
  port (a : in bit_vector (3 downto 0);
        o : out bit);
end caseexpr;

architecture rtl of caseexpr is
begin
  process (a)
  begin
    o <= '0';
    case a (h) is
      when '1' => o <= '1';
      when others => null;
    end case;
  end process;
end rtl;
