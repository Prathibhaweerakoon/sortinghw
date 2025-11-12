FC = gfortran
FFLAGS = -Wall -std=f2008
OBJ = sortnumbers.o main.o
EXEC = sort_test

all: $(EXEC)

%.o: %.f90
	$(FC) $(FFLAGS) -c $<

$(EXEC): $(OBJ)
	$(FC) $(FFLAGS) -o $@ $(OBJ)

clean:
	rm -f *.o $(EXEC)
