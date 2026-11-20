/* Author: Carter Schonwald. Two fixed threads, initially unlocked.
   enter_b and leave_a are ordinary calls on the caller's thread. */
extern void spin_lock(int *), spin_unlock(int *);
int lock_a, lock_b;

int enter_b(void) { spin_lock(&lock_b); return 1; }
int leave_a(void) { spin_unlock(&lock_a); return 2; }
int sum_args(int x, int y) { return x + y; }
int caller(void) {
    spin_lock(&lock_a);
    int r = sum_args(enter_b(), leave_a());
    spin_unlock(&lock_b);
    return r;
}
int peer(void) {
    spin_lock(&lock_b);
    spin_lock(&lock_a);
    spin_unlock(&lock_a);
    spin_unlock(&lock_b);
    return 4;
}
