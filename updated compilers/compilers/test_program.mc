int n = 5;
int i = 0;
float sum = 0.0;
int list[5];

while (i < n) {
    list[i] = i * 2;
    sum = sum + list[i];
    i = i + 1;
}

if (sum >= 10.0) {
    print(sum);
} else {
    print(i);
}