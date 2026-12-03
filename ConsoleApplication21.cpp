#include <stdio.h>
#include <stdlib.h>
#include <queue>
#include <time.h>
#include <locale.h>
#include <string.h>
#include <limits.h>

using namespace std;

#ifndef _MSC_VER
#define scanf_s scanf
#endif

typedef struct Node {
    int vertex;
    int weight;
    struct Node* next;
} Node;

typedef struct {
    int n;
    double p;
    int start;
    int weighted;
    int directed;
    double tBFSm;
    double tBFSl;
} RunRecord;

#define MAX_RECORDS 128
RunRecord history[MAX_RECORDS];
int historyCount = 0;

int currentWeighted = 1;
int currentDirected = 0;

// сохранение результатов
void saveRecord(int n, double p, int start, int type, double t) {
    if (type < 0 || type > 1) return;

    int idx = -1;
    for (int i = 0; i < historyCount; i++) {
        if (history[i].n == n && history[i].p == p &&
            history[i].start == start &&
            history[i].weighted == currentWeighted &&
            history[i].directed == currentDirected) {
            idx = i;
            break;
        }
    }

    if (idx == -1) {
        if (historyCount >= MAX_RECORDS) return;
        idx = historyCount++;
        history[idx].n = n;
        history[idx].p = p;
        history[idx].start = start;
        history[idx].weighted = currentWeighted;
        history[idx].directed = currentDirected;
        history[idx].tBFSm = history[idx].tBFSl = -1.0;
    }

    if (type == 0) history[idx].tBFSm = t;
    else if (type == 1) history[idx].tBFSl = t;
}

// проверка изолированной вершины
int isIsolated(int** A, int n, int v) {
    for (int i = 0; i < n; i++) {
        if (A[v][i] > 0) return 0;
    }
    return 1;
}

// создание списка смежности
Node** createAdjacencyList(int** A, int n) {
    Node** list = (Node**)calloc(n, sizeof(Node*));
    if (list == NULL) return NULL;

    for (int i = 0; i < n; i++) {
        Node* last = NULL;
        for (int j = 0; j < n; j++) {
            if (A[i][j] > 0) {
                Node* newNode = (Node*)malloc(sizeof(Node));
                if (newNode == NULL) {
                    for (int k = 0; k < n; k++) {
                        Node* c = list[k];
                        while (c) {
                            Node* nx = c->next;
                            free(c);
                            c = nx;
                        }
                    }
                    free(list);
                    return NULL;
                }
                newNode->vertex = j;
                newNode->weight = A[i][j];
                newNode->next = NULL;
                if (list[i] == NULL) list[i] = newNode;
                else last->next = newNode;
                last = newNode;
            }
        }
    }
    return list;
}

// освобождение списка смежности
void freeAdjacencyList(Node** list, int n) {
    if (list == NULL) return;
    for (int i = 0; i < n; i++) {
        Node* c = list[i];
        while (c) {
            Node* nx = c->next;
            free(c);
            c = nx;
        }
    }
    free(list);
}

// вывод списка смежности
void printAdjacencyList(Node** list, int n) {
    for (int i = 0; i < n; i++) {
        printf("x%d:", i + 1);
        Node* c = list[i];
        if (!c) printf(" нет смежных вершин");
        while (c) {
            printf(" x%d(%d)", c->vertex + 1, c->weight);
            c = c->next;
        }
        printf("\n");
    }
}

// создание матрицы
int** createMatrix(int n) {
    int** A = (int**)malloc(n * sizeof(int*));
    if (A == NULL) return NULL;

    for (int i = 0; i < n; i++) {
        A[i] = (int*)calloc(n, sizeof(int));
        if (A[i] == NULL) {
            for (int j = 0; j < i; j++) free(A[j]);
            free(A);
            return NULL;
        }
    }
    return A;
}

// освобождение матрицы
void freeMatrix(int** A, int n) {
    if (A == NULL) return;
    for (int i = 0; i < n; i++) free(A[i]);
    free(A);
}

// вывод матрицы смежности
void printMatrix(int** A, int n) {
    printf("    ");
    for (int j = 0; j < n; j++) printf("x%-3d", j + 1);
    printf("\n");

    for (int i = 0; i < n; i++) {
        printf("x%-2d ", i + 1);
        for (int j = 0; j < n; j++) printf("%-4d", A[i][j]);
        printf("\n");
    }
    printf("\nНоль означает отсутствие ребра, положительное число - вес ребра.\n");
}

// генерация графа
void randomFill(int** A, int n, double p, int weighted, int directed) {
    for (int i = 0; i < n; i++) {
        int firstJ = directed ? 0 : i + 1;
        for (int j = firstJ; j < n; j++) {
            if (i == j) continue;

            double r = (double)rand() / (double)RAND_MAX;
            if (r < p) {
                int weight = weighted ? (rand() % 9 + 1) : 1;
                A[i][j] = weight;
                if (!directed) A[j][i] = weight;
            }
        }
    }
}

// поиск расстояний
void BFSD(int** A, int n, int start, int* DIST, int showOrder = 1) {
    std::queue<int> q;
    int* inQueue = (int*)calloc(n, sizeof(int));
    if (inQueue == NULL) return;

    q.push(start);
    DIST[start] = 0;
    inQueue[start] = 1;

    while (!q.empty()) {
        int v = q.front();
        q.pop();
        inQueue[v] = 0;

        if (showOrder) printf("x%d ", v + 1);

        for (int i = 0; i < n; i++) {
            if (A[v][i] > 0) {
                int newDistance = DIST[v] + A[v][i];
                if (DIST[i] == -1 || newDistance < DIST[i]) {
                    DIST[i] = newDistance;
                    if (!inQueue[i]) {
                        q.push(i);
                        inQueue[i] = 1;
                    }
                }
            }
        }
    }

    free(inQueue);
}

// вывод матрицы расстояний
void printDistanceMatrix(int** A, int n) {
    int** distanceMatrix = createMatrix(n);
    if (distanceMatrix == NULL) {
        printf("Ошибка выделения памяти для матрицы расстояний.\n");
        return;
    }

    for (int i = 0; i < n; i++) {
        for (int j = 0; j < n; j++) distanceMatrix[i][j] = -1;
        BFSD(A, n, i, distanceMatrix[i], 0);
    }

    printf("\nМатрица кратчайших расстояний между всеми вершинами:\n");
    printf("      ");
    for (int j = 0; j < n; j++) printf("x%-7d", j + 1);
    printf("\n");

    for (int i = 0; i < n; i++) {
        printf("x%-4d ", i + 1);
        for (int j = 0; j < n; j++) {
            if (distanceMatrix[i][j] == -1) printf("%-8s", "INF");
            else printf("%-8d", distanceMatrix[i][j]);
        }
        printf("\n");
    }

    printf("INF означает, что из данной вершины нет пути до соответствующей вершины.\n");
    freeMatrix(distanceMatrix, n);
}

// поиск расстояний по матрице
double findDistancesBFS(int** A, int n, int start, double p) {
    int* DIST = (int*)malloc(n * sizeof(int));
    if (DIST == NULL) {
        printf("Ошибка выделения памяти.\n");
        return -1.0;
    }
    for (int i = 0; i < n; i++) DIST[i] = -1;

    printf("Порядок обработки вершин: ");
    clock_t t0 = clock();
    BFSD(A, n, start, DIST);
    clock_t t1 = clock();

    double t = (double)(t1 - t0) / CLOCKS_PER_SEC;
    printf("\nВремя выполнения BFSD: %.6f секунд\n", t);

    printf("\nВектор расстояний:\n");
    for (int i = 0; i < n; i++) {
        if (DIST[i] == -1) printf("DIST[x%d] = INF (путь отсутствует)\n", i + 1);
        else printf("DIST[x%d] = %d\n", i + 1, DIST[i]);
    }

    free(DIST);
    saveRecord(n, p, start, 0, t);
    return t;
}

// поиск расстояний по спискам
double findDistancesBFSList(Node** list, int n, int start, double p) {
    int* DIST = (int*)malloc(n * sizeof(int));
    int* inQueue = (int*)calloc(n, sizeof(int));
    if (DIST == NULL || inQueue == NULL) {
        printf("Ошибка выделения памяти.\n");
        free(DIST);
        free(inQueue);
        return -1.0;
    }
    for (int i = 0; i < n; i++) DIST[i] = -1;

    clock_t t0 = clock();
    std::queue<int> q;
    q.push(start);
    DIST[start] = 0;
    inQueue[start] = 1;

    printf("Порядок обработки вершин: ");
    while (!q.empty()) {
        int v = q.front();
        q.pop();
        inQueue[v] = 0;
        printf("x%d ", v + 1);

        Node* c = list[v];
        while (c) {
            int i = c->vertex;
            int newDistance = DIST[v] + c->weight;
            if (DIST[i] == -1 || newDistance < DIST[i]) {
                DIST[i] = newDistance;
                if (!inQueue[i]) {
                    q.push(i);
                    inQueue[i] = 1;
                }
            }
            c = c->next;
        }
    }

    clock_t t1 = clock();
    double t = (double)(t1 - t0) / CLOCKS_PER_SEC;
    printf("\nВремя выполнения BFS (списки): %.6f секунд\n", t);

    printf("\nВектор расстояний:\n");
    for (int i = 0; i < n; i++) {
        if (DIST[i] == -1) printf("DIST[x%d] = INF (путь отсутствует)\n", i + 1);
        else printf("DIST[x%d] = %d\n", i + 1, DIST[i]);
    }

    free(DIST);
    free(inQueue);
    saveRecord(n, p, start, 1, t);
    return t;
}


void printGraphMetrics(int** A, int n) {
    int* DIST = (int*)malloc(n * sizeof(int));
    int* eccentricity = (int*)malloc(n * sizeof(int));
    if (DIST == NULL || eccentricity == NULL) {
        printf("Ошибка выделения памяти при расчёте характеристик графа.\n");
        free(DIST);
        free(eccentricity);
        return;
    }

    int radius = INT_MAX;
    int diameter = 0;

    printf("\nЭксцентриситеты вершин (недостижимые вершины не учитываются):\n");

    for (int start = 0; start < n; start++) {
        for (int i = 0; i < n; i++) DIST[i] = -1;
        BFSD(A, n, start, DIST, 0);

        int maxDistance = 0;
        for (int i = 0; i < n; i++) {
            if (DIST[i] != -1 && DIST[i] > maxDistance) {
                maxDistance = DIST[i];
            }
        }

        eccentricity[start] = maxDistance;
        if (maxDistance < radius) radius = maxDistance;
        if (maxDistance > diameter) diameter = maxDistance;

        printf("e(x%d) = %d\n", start + 1, maxDistance);
    }

    printf("\nРадиус графа r(G) = %d\n", radius);
    printf("Диаметр графа D(G) = %d\n", diameter);

    printf("Центральные вершины: ");
    int first = 1;
    for (int i = 0; i < n; i++) {
        if (eccentricity[i] == radius) {
            if (!first) printf(", ");
            printf("x%d", i + 1);
            first = 0;
        }
    }

    printf("\nПериферийные вершины: ");
    first = 1;
    for (int i = 0; i < n; i++) {
        if (eccentricity[i] == diameter) {
            if (!first) printf(", ");
            printf("x%d", i + 1);
            first = 0;
        }
    }
    printf("\n");

    free(DIST);
    free(eccentricity);
}

// вывод таблицы времени
void printHistoryTable() {
    printf("\nТаблица сравнения времени поиска расстояний (BFS)\n");

    if (historyCount == 0) {
        printf("История пуста.\n");
        return;
    }

    printf("-------------------------------------------------------------------------------------------\n");
    printf("| n    | p    | Взвеш. | Ориент. | Начальная вершина | BFS (матрица), с | BFS (списки), с |\n");
    printf("-------------------------------------------------------------------------------------------\n");

    for (int i = 0; i < historyCount; i++) {
        printf("| %-4d | %-4.2f | %-6s | %-7s | x%-16d | ",
            history[i].n, history[i].p,
            history[i].weighted ? "да" : "нет",
            history[i].directed ? "да" : "нет",
            history[i].start + 1);

        if (history[i].tBFSm >= 0) printf("%-16.6f | ", history[i].tBFSm);
        else printf("%-16s | ", "—");

        if (history[i].tBFSl >= 0) printf("%-15.6f |\n", history[i].tBFSl);
        else printf("%-15s |\n", "—");
    }

    printf("-------------------------------------------------------------------------------------------\n");
}

// вывод параметров запуска
void printUsage(const char* programName) {
    printf("Параметры запуска программы:\n");
    printf("%s --weighted 1|0 --directed 1|0 [--n N] [--p P] [--start V]\n\n", programName);
    printf("--weighted 1 - взвешенный граф; --weighted 0 - невзвешенный граф\n");
    printf("--directed 1 - ориентированный граф; --directed 0 - неориентированный граф\n");
    printf("--n N - количество вершин (по умолчанию 6)\n");
    printf("--p P - вероятность появления ребра от 0 до 1 (по умолчанию 0.30)\n");
    printf("--start V - начальная вершина, нумерация с 1 (по умолчанию 1)\n\n");
    printf("Пример: %s --weighted 1 --directed 0 --n 8 --p 0.35 --start 1\n", programName);
}

// запуск с параметрами командной строки
int runFromCommandLine(int argc, char* argv[]) {
    int n = 6;
    double p = 0.30;
    int startVertex = 1;
    int weightedSet = 0;
    int directedSet = 0;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--help") == 0 || strcmp(argv[i], "-h") == 0) {
            printUsage(argv[0]);
            return 0;
        }
        else if (strcmp(argv[i], "--weighted") == 0 && i + 1 < argc) {
            currentWeighted = atoi(argv[++i]);
            weightedSet = 1;
        }
        else if (strcmp(argv[i], "--directed") == 0 && i + 1 < argc) {
            currentDirected = atoi(argv[++i]);
            directedSet = 1;
        }
        else if (strcmp(argv[i], "--n") == 0 && i + 1 < argc) {
            n = atoi(argv[++i]);
        }
        else if (strcmp(argv[i], "--p") == 0 && i + 1 < argc) {
            p = atof(argv[++i]);
        }
        else if (strcmp(argv[i], "--start") == 0 && i + 1 < argc) {
            startVertex = atoi(argv[++i]);
        }
        else {
            printf("Неизвестный параметр или отсутствует его значение: %s\n\n", argv[i]);
            printUsage(argv[0]);
            return 1;
        }
    }

    if (!weightedSet || !directedSet) {
        printf("Необходимо указать параметры --weighted и --directed.\n\n");
        printUsage(argv[0]);
        return 1;
    }
    if ((currentWeighted != 0 && currentWeighted != 1) ||
        (currentDirected != 0 && currentDirected != 1) ||
        n <= 0 || p < 0.0 || p > 1.0 || startVertex < 1 || startVertex > n) {
        printf("Некорректные значения параметров.\n\n");
        printUsage(argv[0]);
        return 1;
    }

    srand((unsigned)time(NULL));
    int** A = createMatrix(n);
    if (A == NULL) {
        printf("Ошибка выделения памяти.\n");
        return 1;
    }

    randomFill(A, n, p, currentWeighted, currentDirected);

    printf("\nГраф, созданный с параметрами командной строки:\n");
    printf("Тип графа: %s, %s\n",
        currentWeighted ? "взвешенный" : "невзвешенный",
        currentDirected ? "ориентированный" : "неориентированный");
    printf("Количество вершин: %d, вероятность ребра: %.2f\n", n, p);
    printMatrix(A, n);

    printf("Начальная вершина: x%d\n", startVertex);
    findDistancesBFS(A, n, startVertex - 1, p);
    printDistanceMatrix(A, n);
    printGraphMetrics(A, n);


    freeMatrix(A, n);
    return 0;
}


int main(int argc, char* argv[]) {
    setlocale(LC_ALL, "Russian");
    setlocale(LC_NUMERIC, "C");
    srand((unsigned)time(NULL));

    if (argc > 1) {
        return runFromCommandLine(argc, argv);
    }

    int** A = NULL;
    int n = 0;
    double p = 0.0;
    int startVertex = -1;
    int running = 1;

    while (running) {
        int choice;

        printf("\nМеню:\n");
        printf("1 - Создать граф\n");
        printf("2 - Поиск расстояний BFS по матрице\n");
        printf("3 - Поиск расстояний BFS по спискам\n");
        printf("4 - Радиус, диаметр, центральные и периферийные вершины\n");
        printf("5 - Сравнить время BFS по матрице и спискам\n");
        printf("0 - Выход\n");
        printf("Ваш выбор: ");

        if (scanf_s("%d", &choice) != 1) {
            printf("Ошибка ввода.\n");
            while (getchar() != '\n');
            continue;
        }

        switch (choice) {
        case 1: {
            int newN;
            double newP;
            int newWeighted;
            int newDirected;

            printf("Введите количество вершин: ");
            if (scanf_s("%d", &newN) != 1) {
                while (getchar() != '\n');
                break;
            }

            printf("Введите вероятность ребра (0..1): ");
            if (scanf_s("%lf", &newP) != 1) {
                while (getchar() != '\n');
                break;
            }

            printf("Взвешенный граф? (1 - да, 0 - нет): ");
            if (scanf_s("%d", &newWeighted) != 1) {
                while (getchar() != '\n');
                break;
            }

            printf("Ориентированный граф? (1 - да, 0 - нет): ");
            if (scanf_s("%d", &newDirected) != 1) {
                while (getchar() != '\n');
                break;
            }

            if (newN <= 0 || newP < 0 || newP > 1 ||
                (newWeighted != 0 && newWeighted != 1) ||
                (newDirected != 0 && newDirected != 1)) {
                printf("Неверные данные.\n");
                break;
            }

            int** B = createMatrix(newN);
            if (!B) {
                printf("Ошибка памяти\n");
                break;
            }

            currentWeighted = newWeighted;
            currentDirected = newDirected;
            randomFill(B, newN, newP, currentWeighted, currentDirected);

            freeMatrix(A, n);
            A = B;
            n = newN;
            p = newP;
            historyCount = 0;

            printf("\nСоздан %s %s граф.\n",
                currentWeighted ? "взвешенный" : "невзвешенный",
                currentDirected ? "ориентированный" : "неориентированный");
            printf("Матрица смежности графа G:\n");
            printMatrix(A, n);

            int inputStart;
            printf("\nВведите начальную вершину (1-%d): ", newN);
            if (scanf_s("%d", &inputStart) != 1) {
                while (getchar() != '\n');
                startVertex = -1;
                break;
            }
            if (inputStart < 1 || inputStart > newN) {
                printf("Неверная вершина. Начальная вершина не выбрана.\n");
                startVertex = -1;
                break;
            }

            startVertex = inputStart - 1;
            printf("Выбранная начальная вершина: x%d\n", startVertex + 1);
            if (isIsolated(A, n, startVertex)) {
                printf("У выбранной вершины нет исходящих рёбер. Расстояния до остальных вершин будут INF, если пути отсутствуют.\n");
            }
            break;
        }

        case 2: {

            if (!A) {
                printf("Сначала создайте граф\n");
                break;
            }
            if (startVertex < 0) {
                printf("Для текущего графа не выбрана корректная начальная вершина\n");
                break;
            }
            printf("\nМатрица смежности текущего графа G:\n");
            printMatrix(A, n);
            printDistanceMatrix(A, n);
            printf("\nПоиск расстояний от начальной вершины x%d:\n", startVertex + 1);
            findDistancesBFS(A, n, startVertex, p);
            break;
        }

        case 3: {

            if (!A) {
                printf("Сначала создайте граф\n");
                break;
            }
            if (startVertex < 0) {
                printf("Для текущего графа не выбрана корректная начальная вершина\n");
                break;
            }

            Node** list = createAdjacencyList(A, n);
            if (!list) {
                printf("Ошибка создания списков смежности\n");
                break;
            }
            printAdjacencyList(list, n);
            printf("\n");
            findDistancesBFSList(list, n, startVertex, p);
            freeAdjacencyList(list, n);
            break;
        }

        case 4: {

            if (!A) {
                printf("Сначала создайте граф\n");
                break;
            }
            printf("\nМатрица смежности текущего графа G:\n");
            printMatrix(A, n);
            printDistanceMatrix(A, n);
            printGraphMetrics(A, n);
            break;
        }

        case 5: {

            if (!A || startVertex < 0) {
                printf("Сначала создайте граф и выберите начальную вершину.\n");
                break;
            }

            printf("=== BFS по матрице смежности ===\n");
            findDistancesBFS(A, n, startVertex, p);

            printf("\n=== BFS по спискам смежности ===\n");
            Node** list = createAdjacencyList(A, n);
            if (!list) {
                printf("Ошибка создания списков смежности\n");
                break;
            }
            printAdjacencyList(list, n);
            findDistancesBFSList(list, n, startVertex, p);
            freeAdjacencyList(list, n);

            printHistoryTable();
            break;
        }

        case 0:
            running = 0;
            break;

        default:
            printf("Неверный пункт\n");
            break;
        }

        if (running) {
            printf("\nEnter для возврата в меню...");
            while (getchar() != '\n');
            getchar();
#ifdef _WIN32
            system("cls");
#else
            system("clear");
#endif
        }
    }

    freeMatrix(A, n);
    printf("Программа завершена.\n");
    return 0;
}
