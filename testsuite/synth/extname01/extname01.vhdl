--  Extended identifiers.
entity extname01 is
  port (\as\ : in bit;
        \A b\ : in bit;
        r : out bit);
end extname01;

architecture rtl of extname01 is
  signal \signal\, \x y\, \X Y\ : bit;
begin
  \signal\ <= \as\ xor \A b\;
  \x y\ <= not \signal\;
  \X Y\ <= \x y\ and \as\;
  r <= \X Y\;
end rtl;
