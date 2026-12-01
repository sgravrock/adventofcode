#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct thing {
	int id;
	int count;
};

struct thing *find(struct thing *things, int n_things, int id);
int compare_things(const void *thing1, const void *thing2);


int main(void) {
	size_t n_things = 0, capacity = 500; // just enough
	struct thing things[capacity];

	char buf[80];

	while (fgets(buf, sizeof buf, stdin)) {
		int id = atoi(buf);
		struct thing *t = find(things, n_things, id);

		if (t) {
			t->count++;
		} else if (n_things == capacity) {
			fputs("too many things (increase capacity)", stderr);
			return EXIT_FAILURE;
		} else {
			things[n_things].id = id;
			things[n_things].count = 1;
			n_things++;
		}
	}

	qsort(things, n_things, sizeof *things, compare_things);
	int result = things[0].id * things[1].id * things[2].id;
	printf("%d\n", result);

	return 0;
}

struct thing *find(struct thing *things, int n_things, int id) {
	for (int i = 0; i < n_things; i++) {
		if (things[i].id == id) {
			return things + i;
		}
	}

	return NULL;
}

int compare_things(const void *thing1, const void *thing2) {
	int count1 = ((struct thing *)thing1)->count;
	int count2 = ((struct thing *)thing2)->count;

	if (count1 < count2) {
		return -1;
	} else if (count1 > count2) {
		return 1;
	} else {
		return 0;
	}
}
