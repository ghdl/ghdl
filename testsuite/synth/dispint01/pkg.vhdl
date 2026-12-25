package pkg is
  type x_coord is range 0 to 639;
  type speed_t is range -639 to 639;
  subtype small_x is x_coord range 0 to 100;
end package;
