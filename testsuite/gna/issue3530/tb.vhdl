library ieee;
use ieee.fixed_pkg.all;

entity periodic_lut is
  generic(
    function AMPLITUDE(phase: real) return real
  );
  port(
    phase: in u_ufixed
  );
begin

end entity;

architecture rtl of periodic_lut is
begin
end architecture;


library ieee;
use ieee.math_real.all;
use ieee.fixed_pkg.all;

entity tb is
end entity;

architecture tb of tb is
  signal phase: u_ufixed(-1 downto -12);
begin

  sin_lut : entity work.periodic_lut
    generic map(
      AMPLITUDE => sin
    )
    port map(
      phase => phase
    );

end architecture;
