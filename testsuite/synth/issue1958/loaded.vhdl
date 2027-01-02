--  Units loaded from a library for synthesis.
package loaded_pkg is
  constant c : bit := '1';
end loaded_pkg;

`if TOOL_TYPE = "SYNTHESIS" then
  `error "after the package"
`end if

entity loaded is
  port (o : out bit);
end loaded;

architecture behav of loaded is
begin
  `if TOOL_TYPE = "SYNTHESIS" then
  `warning "for synthesis"
  `end if
  o <= work.loaded_pkg.c;
end behav;

`if TOOL_TYPE = "SYNTHESIS" then
  `error "after the architecture"
`end if

entity not_loaded is
end not_loaded;
