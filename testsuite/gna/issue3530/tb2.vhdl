library ieee;
use ieee.fixed_pkg.all;

entity periodic_lut2 is
  port(
    phase: in u_ufixed
  );
begin

end entity;

architecture rtl of periodic_lut2 is
begin
end architecture;


library ieee;
use ieee.math_real.all;
use ieee.fixed_pkg.all;

entity tb2 is
end entity;

architecture tb of tb2 is
  signal phase: u_ufixed(-1 downto -12);
begin

  sin_lut : entity work.periodic_lut2
    port map(
      phase => phase
    );

end architecture;
