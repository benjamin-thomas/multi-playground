import { Component, inject, signal } from '@angular/core';
import { HttpClient } from '@angular/common/http';

// Naive: every answer is applied as it lands, whatever its age. Kept as the
// reference: it shows both bugs.

const api = 'http://127.0.0.1:4400';

type User = { id: string; name: string };

@Component({
  selector: 'app-root',
  template: `
    <h1>Users (Angular)</h1>
    <header>
      <input placeholder="Search" [value]="search()" (input)="onSearch($any($event.target).value)" autofocus />
      <button (click)="dialog.set({ name: '', saving: false })">New user</button>
    </header>

    @if (users().length === 0) {
      <p class="empty">No users</p>
    } @else {
      <ul class="users">
        @for (user of users(); track user.id) {
          <li>{{ user.name }}</li>
        }
      </ul>
    }

    @if (dialog(); as d) {
      <div class="backdrop">
        <form class="dialog" (submit)="$event.preventDefault(); save()">
          <h2>New user</h2>
          <input placeholder="Name" [value]="d.name" (input)="onName($any($event.target).value)" autofocus />
          <div class="actions">
            <button type="button" (click)="dialog.set(null)" [disabled]="d.saving">Cancel</button>
            <button type="submit" [disabled]="d.saving || !d.name">{{ d.saving ? 'Saving…' : 'Save' }}</button>
          </div>
        </form>
      </div>
    }
  `,
})
export class Naive {
  private readonly http = inject(HttpClient);

  protected readonly search = signal('');
  protected readonly users = signal<User[]>([]);
  protected readonly dialog = signal<{ name: string; saving: boolean } | null>(null);

  constructor() {
    this.fetchUsers('');
  }

  protected onSearch(search: string) {
    this.search.set(search);
    this.fetchUsers(search);
  }

  protected onName(name: string) {
    this.dialog.update((d) => d && { ...d, name });
  }

  protected save() {
    const d = this.dialog();
    if (!d) return;
    this.dialog.set({ ...d, saving: true });
    this.http.post<{ users: User[] }>(`${api}/api/users`, { name: d.name, search: this.search() }).subscribe({
      next: ({ users }) => {
        this.users.set(users);
        this.dialog.set(null);
      },
      error: () => this.dialog.update((d) => d && { ...d, saving: false }),
    });
  }

  private fetchUsers(search: string) {
    this.http
      .get<{ users: User[] }>(`${api}/api/users`, { params: { search } })
      .subscribe(({ users }) => this.users.set(users));
  }
}
