import csv
import sys
from collections import defaultdict

import matplotlib.pyplot as plt


def load_results(path="results.csv"):
    data = defaultdict(lambda: {"n": [], "conflicts": [], "time": []})
    with open(path, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            mode = row["mode"]
            data[mode]["n"].append(int(row["n_planes"]))
            data[mode]["conflicts"].append(float(row["avg_conflicts"]))
            data[mode]["time"].append(float(row["avg_time_in_circle"]))
    return data


def main():
    csv_path = sys.argv[1] if len(sys.argv) > 1 else "results.csv"
    data = load_results(csv_path)

    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12, 5))

    for mode, label, marker in [
        ("baseline", "Baseline (trajectoire directe)", "o"),
        ("rl", "Agent RL (Double DQN)", "s"),
    ]:
        if mode in data:
            ax1.plot(data[mode]["n"], data[mode]["conflicts"], marker=marker, label=label)
            ax2.plot(data[mode]["n"], data[mode]["time"], marker=marker, label=label)

    ax1.set_title("Nombre de conflits vs Nombre d'avions")
    ax1.set_xlabel("Nombre d'avions dans le secteur")
    ax1.set_ylabel("Conflits moyens par simulation")
    ax1.grid(True, alpha=0.3)
    ax1.legend()

    ax2.set_title("Temps moyen dans le cercle vs Nombre d'avions")
    ax2.set_xlabel("Nombre d'avions dans le secteur")
    ax2.set_ylabel("Temps moyen dans le secteur (s)")
    ax2.grid(True, alpha=0.3)
    ax2.legend()

    plt.tight_layout()
    plt.savefig("performance.png", dpi=150)
    print("Graphique sauvegarde dans performance.png")
    plt.show()


if __name__ == "__main__":
    main()
