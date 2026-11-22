import { Component, inject } from '@angular/core';
import { AsyncPipe } from '@angular/common';
import { HttpClient } from '@angular/common/http';
import { takeUntilDestroyed } from '@angular/core/rxjs-interop';
import { BehaviorSubject, catchError, EMPTY, map, merge, Subject, switchAll, tap } from 'rxjs';

// switchAll: the search and the creation go through one stream, so a new
// request of either kind drops the one still in flight. Both scenarios are
// settled. The dropped request is still handled by the server: only the
// listening stops.
//
// All RxJS, no signal: each piece of state is a BehaviorSubject, shown with
// the async pipe (zoneless: the pipe is what tells Angular to re-render).

const api = 'http://127.0.0.1:4400';

type User = { id: string; name: string; };
type Dialog = { name: string; saving: boolean; } | null;

@Component({
  selector: 'app-root',
  imports: [AsyncPipe],
  template: `
    <h1>Users (Angular)</h1>
    <header>
      <input placeholder="Search" [value]="search$ | async" (input)="onSearch($any($event.target).value)" autofocus />
      <button (click)="dialog$.next({ name: '', saving: false })">New user</button>
    </header>

    @let users = (users$ | async) ?? [];
    @if (users.length === 0) {
      <p class="empty">No users</p>
    } @else {
      <ul class="users">
        @for (user of users; track user.id) {
          <li>{{ user.name }}</li>
        }
      </ul>
    }

    @if (dialog$ | async; as d) {
      <div class="backdrop">
        <form class="dialog" (submit)="$event.preventDefault(); save()">
          <h2>New user</h2>
          <input placeholder="Name" [value]="d.name" (input)="onName($any($event.target).value)" autofocus />
          <div class="actions">
            <button type="button" (click)="dialog$.next(null)" [disabled]="d.saving">Cancel</button>
            <button type="submit" [disabled]="d.saving || !d.name">{{ d.saving ? 'Saving…' : 'Save' }}</button>
          </div>
        </form>
      </div>
    }
  `,
})
export class SwitchAll {
  private readonly http = inject(HttpClient);

  // The upstream source: every search term typed, starting with ''.
  protected readonly search$ = new BehaviorSubject('');
  protected readonly users$ = new BehaviorSubject<User[]>([]);
  protected readonly dialog$ = new BehaviorSubject<Dialog>(null);

  private readonly creations$ = new Subject<string>();

  constructor() {
    // Each source becomes its own request, not yet sent (an HttpClient
    // observable only leaves when subscribed). switchAll subscribes to the
    // latest one and drops the one still in flight: HttpClient aborts it.
    merge(
      this.search$.pipe(map((search) => this.fetchUsers(search))),
      this.creations$.pipe(map((name) => this.createUser(name))),
    )
      .pipe(switchAll(), takeUntilDestroyed())
      .subscribe(({ users }) => this.users$.next(users));
  }

  private fetchUsers(search: string) {
    return this.http.get<{ users: User[] }>(`${api}/api/users`, { params: { search } }).pipe(
      catchError(() => EMPTY), // an error must not end the whole stream
    );
  }

  private createUser(name: string) {
    return this.http.post<{ users: User[] }>(`${api}/api/users`, { name, search: this.search$.value }).pipe(
      tap(() => this.dialog$.next(null)), // created: close the dialog
      catchError(() => {
        const d = this.dialog$.value;
        if (d) this.dialog$.next({ ...d, saving: false }); // failed: Save again
        return EMPTY;
      }),
    );
  }

  protected onSearch(search: string) {
    this.search$.next(search);
  }

  protected onName(name: string) {
    const d = this.dialog$.value;
    if (d) this.dialog$.next({ ...d, name });
  }

  protected save() {
    const d = this.dialog$.value;
    if (!d) return;
    this.dialog$.next({ ...d, saving: true });
    this.creations$.next(d.name);
  }
}
