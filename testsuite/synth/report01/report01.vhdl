library ieee;
use ieee.std_logic_1164.all;

--  The text and the severity depend on a signal, but the statements are
--  executed during the synthesis.
entity report01 is
  port (d : in std_logic_vector (7 downto 0);
        q : out std_logic);
end report01;

architecture behav of report01 is
  function f (b : std_logic) return string is
  begin
    if b = '1' then
      return "one";
    else
      return "two";
    end if;
  end f;
begin
  q <= d (0);

  assert false report f (d (0)) severity note;
  assert false report "always"
    severity severity_level'val (boolean'pos (d (0) = '1'));
end behav;
