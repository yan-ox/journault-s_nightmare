#include <assert.h>
#include <stdlib.h>
#include <stdio.h>

//R.5-1
typedef struct simple_chain {
    int etiq;
    struct simple_chain* suiv;
}chain1;
typedef chain1* liste1;
//R.5-2
typedef struct double_chain {
    int etiq;
    struct double_chain* suiv;
    struct double_chain* av;
}chain2;
//R.5-3
typedef struct intstring_chain_s {
    int etiqint;
    char* etiqstring;
    struct intstring_chain_s* suiv;
}intstring_chain;
typedef intstring_chain* intstring_list;
//R.5-4
typedef struct inttab_chain_s {
    int etiqint;
    int* etiqtab;
    struct inttab_chain_s* suiv;
}inttab_chain;
typedef inttab_chain* inttab_list;

typedef struct liste2_s{
    chain2* debut;
    chain2* fin;
}liste2;

//Journault's list
typedef struct s_cell cell;
struct s_cell {
    int val ;
    cell* next ; /* adresse de la cell. suivante ou NULL en fin de liste */
};
/* adresse de la 1ere cellule ou NULL pr la liste vide */
typedef cell* liste_c;

//R.5-5
cell* create_cell(int x){
    cell* l = malloc(sizeof(cell));
    l->val = x;
    l->next = NULL;
    return l;
}
//R.5-6
void affiche_list(liste_c l){
    cell* cache = l;
    printf("[");
    while(cache != NULL){
        if(cache->next == NULL){
            printf("%d", cache->val);
        }else{
            printf("%d, ", cache->val);
        }
        cache = cache->next;
    }
    printf("]\n");
}
//R.5-7
liste_c n_premier(int n){
    if (n == 0){return NULL;}
    liste_c l = create_cell(0);
    cell* c = l;
    for(int i = 1; i < n; i++){
        c->next = create_cell(i);
        c = c->next;
    }
    return l;
}
//R.5-8
void free_list(liste_c l){
    cell* p = l;
    int cpt = 0;
    while (p != NULL){
        cell* temp = p->next;
        free(p);
        p = temp;
        cpt ++;
        assert(cpt < 20);
    }
}
//R.5-9
liste_c list_from_tab(int* t, int n){
    if (n == 0){return NULL;}
    liste_c l = create_cell(t[0]);
    cell* c = l;
    for(int i = 1; i < n; i++){
        c->next = create_cell(t[i]);
        c = c->next;
    }
    return l;
}
//R.5-10
int long_list(liste_c l){
    int cpt = 0;
    liste_c l1 = l;
    while (l1 != NULL){
        cpt += 1;
        l1 = l1->next;
    }
    return cpt;
}
int* tab_from_list(liste_c l){
    int n = long_list(l);
    int* t = malloc(n * sizeof(int));
    liste_c l1 = l;
    for(int i = 0; i < n; i ++){
        t[i] = l1->val;
        l1 = l1->next;
    }
    return t;
}

//R.5-11
liste_c list_fus(liste_c l1, liste_c l2){
    cell* res = l2;
    cell* p1 = l1;
    while(p1 != NULL){
        cell* new = create_cell(p1->val);
        new->next = res;
        res = new;
        p1 = p1->next;
    }
    return res;
}

//R. 5-12
liste_c miroir(liste_c l1){
    return list_fus(l1, NULL); 
}

//R. 5-13
liste_c copy(liste_c l1){
    liste_c temp = miroir(l1);
    liste_c lm = miroir(temp);
    free_list(temp);
    return lm;
}

//R. 5-14
void tronque_liste(liste_c*  pl1, int k){
    liste_c* p = pl1;
    while(k > 0){
        k --;
        p = &((*p)->next);
    }
    cell* to_delete = *p;
    *p = NULL;
    free_list(to_delete);
}

//R. 5-15
void tronque_liste_mieux(liste_c*  pl1, int k){
    liste_c* p = pl1;
    while(*p != NULL && k > 0){
        k --;
        p = &((*p)->next);
    }
    if(p == NULL){return;}
    cell* to_delete = *p;
    *p = NULL;
    free_list(to_delete);
}

//R. 5-16
liste_c aux(liste_c todo, liste_c res){
    if(todo == NULL){return res;}
    cell * reste = todo->next;
    todo->next = res;
    return aux(todo, reste);
}

void miroir(liste_c* pl){
    *pl = aux(*pl, NULL);
}

void main(){
    liste_c l = n_premier(7);
    affiche_list(l);
    int t[8] = {4, 5, 7, 86, 5, 3, 2, 98};
    liste_c l2 = list_from_tab(t, 8);
    affiche_list(l2);
    affiche_list(miroir(l2));
    affiche_list(copy(l2));
    affiche_list(l);
    liste_c l3 = list_fus(l, l2);
    affiche_list(l);
    affiche_list(l2);
    affiche_list(l3);
    tronque_liste(&l3, 4);
    tronque_liste_mieux(&l3, 4);
    affiche_list(l3);
    free_list(l);
    free_list(l2);
    printf("l2\n");
    free_list(l3);
    printf("l3\n");
}