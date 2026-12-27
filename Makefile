.POSIX:
.SUFFIXES:

PREFIX     = /usr/local
FC         = gfortran
AR         = ar
CP         = /bin/cp
RM         = /bin/rm
MKDIR      = /bin/mkdir
PKG_CONFIG = pkg-config
FFLAGS     = -O2 -std=f2023
ARFLAGS    = rcs
LDFLAGS    =
LDLIBS     = `$(PKG_CONFIG) --libs libevent`
BUILD_DIR  = build/make
DEST_DIR   =

OBJECTS = $(BUILD_DIR)/combat.o \
          $(BUILD_DIR)/combat_clock.o \
          $(BUILD_DIR)/combat_command.o \
          $(BUILD_DIR)/combat_const.o \
          $(BUILD_DIR)/combat_event.o \
          $(BUILD_DIR)/combat_geometry.o \
          $(BUILD_DIR)/combat_gorn.o \
          $(BUILD_DIR)/combat_kind.o \
          $(BUILD_DIR)/combat_log.o \
          $(BUILD_DIR)/combat_physics.o \
          $(BUILD_DIR)/combat_prng.o \
          $(BUILD_DIR)/combat_report.o \
          $(BUILD_DIR)/combat_resource.o \
          $(BUILD_DIR)/combat_session.o \
          $(BUILD_DIR)/combat_string.o \
          $(BUILD_DIR)/combat_type.o \
          $(BUILD_DIR)/combat_weapon.o \
          $(BUILD_DIR)/combat_world.o

all: $(BUILD_DIR)/combat-server

libcombat.a: $(BUILD_DIR)/libcombat.a

$(BUILD_DIR)/libcombat.a: $(OBJECTS)
	$(AR) $(ARFLAGS) $@ $(OBJECTS)

$(BUILD_DIR)/combat_kind.o: src/combat_kind.f90 Makefile
	$(MKDIR) -p $(BUILD_DIR)
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_kind.f90 -o $@

$(BUILD_DIR)/combat_const.o: src/combat_const.f90 $(BUILD_DIR)/combat_kind.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_const.f90 -o $@

$(BUILD_DIR)/combat_clock.o: src/combat_clock.f90 $(BUILD_DIR)/combat_kind.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_clock.f90 -o $@

$(BUILD_DIR)/combat_event.o: src/combat_event.F90 $(BUILD_DIR)/combat_kind.o $(BUILD_DIR)/combat_log.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_event.F90 -o $@

$(BUILD_DIR)/combat_log.o: src/combat_log.f90 $(BUILD_DIR)/combat_clock.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_log.f90 -o $@

$(BUILD_DIR)/combat_geometry.o: src/combat_geometry.f90 $(BUILD_DIR)/combat_const.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_geometry.f90 -o $@

$(BUILD_DIR)/combat_type.o: src/combat_type.f90 $(BUILD_DIR)/combat_const.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_type.f90 -o $@

$(BUILD_DIR)/combat_gorn.o: src/combat_gorn.f90 $(BUILD_DIR)/combat_clock.o $(BUILD_DIR)/combat_prng.o $(BUILD_DIR)/combat_type.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_gorn.f90 -o $@

$(BUILD_DIR)/combat_physics.o: src/combat_physics.f90 $(BUILD_DIR)/combat_clock.o $(BUILD_DIR)/combat_geometry.o $(BUILD_DIR)/combat_type.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_physics.f90 -o $@

$(BUILD_DIR)/combat_prng.o: src/combat_prng.f90 $(BUILD_DIR)/combat_kind.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_prng.f90 -o $@

$(BUILD_DIR)/combat_string.o: src/combat_string.f90 $(BUILD_DIR)/combat_kind.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_string.f90 -o $@

$(BUILD_DIR)/combat_resource.o: src/combat_resource.f90 $(BUILD_DIR)/combat_type.o $(BUILD_DIR)/combat_clock.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_resource.f90 -o $@

$(BUILD_DIR)/combat_world.o: src/combat_world.f90 $(BUILD_DIR)/combat_gorn.o $(BUILD_DIR)/combat_physics.o $(BUILD_DIR)/combat_prng.o $(BUILD_DIR)/combat_resource.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_world.f90 -o $@

$(BUILD_DIR)/combat_weapon.o: src/combat_weapon.f90 $(BUILD_DIR)/combat_type.o $(BUILD_DIR)/combat_geometry.o $(BUILD_DIR)/combat_gorn.o $(BUILD_DIR)/combat_clock.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_weapon.f90 -o $@

$(BUILD_DIR)/combat_report.o: src/combat_report.f90 $(BUILD_DIR)/combat_clock.o $(BUILD_DIR)/combat_type.o $(BUILD_DIR)/combat_weapon.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_report.f90 -o $@

$(BUILD_DIR)/combat_command.o: src/combat_command.f90 $(BUILD_DIR)/combat_resource.o $(BUILD_DIR)/combat_world.o $(BUILD_DIR)/combat_weapon.o $(BUILD_DIR)/combat_report.o $(BUILD_DIR)/combat_string.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_command.f90 -o $@

$(BUILD_DIR)/combat_session.o: src/combat_session.f90 $(BUILD_DIR)/combat_event.o $(BUILD_DIR)/combat_command.o $(BUILD_DIR)/combat_weapon.o $(BUILD_DIR)/combat_string.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat_session.f90 -o $@

$(BUILD_DIR)/combat.o: src/combat.f90 $(BUILD_DIR)/combat_const.o $(BUILD_DIR)/combat_event.o $(BUILD_DIR)/combat_gorn.o $(BUILD_DIR)/combat_log.o $(BUILD_DIR)/combat_physics.o $(BUILD_DIR)/combat_prng.o $(BUILD_DIR)/combat_session.o $(BUILD_DIR)/combat_string.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c src/combat.f90 -o $@

$(BUILD_DIR)/main.o: app/main.f90 $(BUILD_DIR)/combat.o Makefile
	$(FC) $(FFLAGS) -J$(BUILD_DIR) -I$(BUILD_DIR) -c app/main.f90 -o $@

$(BUILD_DIR)/combat-server: $(BUILD_DIR)/main.o $(BUILD_DIR)/libcombat.a
	$(FC) $(FFLAGS) $(LDFLAGS) -o $@ $(BUILD_DIR)/main.o $(BUILD_DIR)/libcombat.a $(LDLIBS)

install: all FORCE
	$(MKDIR) -p "$(DEST_DIR)$(PREFIX)/bin"
	$(MKDIR) -p "$(DEST_DIR)$(PREFIX)/lib"
	$(MKDIR) -p "$(DEST_DIR)$(PREFIX)/include/combat"
	$(CP) $(BUILD_DIR)/combat-server "$(DEST_DIR)$(PREFIX)/bin/"
	$(CP) $(BUILD_DIR)/libcombat.a "$(DEST_DIR)$(PREFIX)/lib/"
	$(CP) $(OBJECTS:.o=.mod) "$(DEST_DIR)$(PREFIX)/include/combat/"

clean: FORCE
	$(RM) -rf build/make

FORCE:
