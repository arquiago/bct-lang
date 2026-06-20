#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// BCT Strings are just C char* for the MVP
void print(char* str) {
    printf("%s\n", str);
}

char* readLine(void* unit) {
    char buffer[1024];
    if (fgets(buffer, 1024, stdin)) {
        // Remove newline if present
        buffer[strcspn(buffer, "\n")] = 0;
        return strdup(buffer);
    }
    return strdup("");
}

char* concat(char* s1, char* s2) {
    char* result = malloc(strlen(s1) + strlen(s2) + 1);
    strcpy(result, s1);
    strcat(result, s2);
    return result;
}