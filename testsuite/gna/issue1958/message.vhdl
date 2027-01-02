entity message is
end message;

`warning "100% sure: a ""warning"""
`if VHDL_VERSION < "2008" then
`error "skipped"
`warning "skipped"
`else
architecture behav of message is
  `warning "selected" -- Comment
begin
end behav;
`end if
