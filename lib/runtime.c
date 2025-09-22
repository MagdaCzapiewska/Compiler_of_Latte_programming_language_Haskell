#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void printInt(int x) {
	printf("%d\n", x);
}

void printString(char *s) {
	printf("%s\n", s);
}

void error() {
	printf("runtime error\n");
	exit(1);
}

int readInt() {
	int x;
	scanf("%d", &x);
	getchar(); // Usuwa '\n' z bufora wejściowego
	return x;
}

char* readString() {
	size_t max_size = 1024;
	
    char *buffer = malloc(max_size * sizeof(char));
    if (buffer == NULL) {
        printf("Memory allocation failed!\n");
        exit(1);
    }

    if (fgets(buffer, max_size, stdin) == NULL) {
        free(buffer);
        return NULL;
    }

    size_t len = strlen(buffer);
    if (len > 0 && buffer[len - 1] == '\n') {
        buffer[len - 1] = '\0';
    }

    return buffer;
}

char* concat(char* s1, char* s2) {
	char* t = malloc(strlen(s1) + strlen(s2) + 1);
	return strcat(strcpy(t, s1), s2);
}
