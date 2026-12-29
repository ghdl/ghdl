library ieee;
use ieee.std_logic_1164.all;

entity matchcase01 is
  port (s : std_ulogic;
        b : bit_vector (1 downto 0);
        o, p, q : out std_ulogic_vector (1 downto 0));
end matchcase01;

architecture behav of matchcase01 is
  function dec (v : std_ulogic) return std_ulogic_vector is
  begin
    case? v is
      when '1'    => return "01";
      when '0'    => return "10";
      when others => return "11";
    end case?;
  end dec;

  --  Evaluated during elaboration.
  constant c : std_ulogic_vector := dec ('H') & dec ('L');
begin
  process (all)
  begin
    case? s is
      when '1'    => o <= "01";
      when '0'    => o <= "10";
      when others => o <= "11";
    end case?;

    case? b is
      when "10"   => p <= "01";
      when "01"   => p <= "10";
      when others => p <= "11";
    end case?;
  end process;

  q <= c (0 to 1) when s = '1' else c (2 to 3);
end behav;
