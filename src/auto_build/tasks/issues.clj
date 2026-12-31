(ns auto-build.tasks.issues
  "Shows on GitHub which issues are started, and which are done but not published yet: the label of the issue and its
  status in the projects of the organization say the same. It is read from the commits of a work: one citing an issue
  between brackets in its title starts it, one closing it is its end, to deliver.

  It runs on the computer, with its `gh` login: the token of a workflow can't change the project of an organization. It
  never fails a delivery: what GitHub refuses is told. A repository without these labels, or a project without these
  statuses, is left as it is."
  (:require
   [cheshire.core  :as json]
   [clojure.string :as str]))

(def started "The label of an issue under way, and its status." ["en cours" "En cours"])

(def delivering
  "The label of an issue done, not on the published branch yet, and its status."
  ["livraison en cours" "Livraison en cours"])

(def done "The status of a closed issue." "Fait")

(def waiting
  "The labels of an issue put aside: citing it does not start it."
  #{"en attente" "gelé" "bloquant"})

;; ********************************************************************************
;; *** What is to be done
;; ********************************************************************************

(def ^:private issue-re #"(?<![\w/&.-])(?:(?:([\w.-]+)/)?([\w.-]+))?#(\d+)\b")

(def ^:private closing-re
  #"(?i)\b(?:close[sd]?|fix(?:e[sd])?|resolve[sd]?):?\s+((?:(?:[\w.-]+/)?[\w.-]+)?#\d+)\b")

(defn- issues-in
  "The issues the `text` cites, `[owner repository number]`, those of the repository `own`, `owner/name`, by default."
  [own text]
  (let [[own-owner own-name] (str/split own #"/")]
    (for [[_ owner repository number] (re-seq issue-re text)]
      [(or owner own-owner) (or repository own-name) (parse-long number)])))

(defn- worked-on
  "What the title of the commit `message` holds between brackets: an issue cited elsewhere is only talked about."
  [message]
  (str/join " " (re-seq #"\([^()]*\)" (or (first (str/split-lines (str/trim message))) ""))))

(defn cited
  "What the `messages` of the commits of a work in the repository `own` say of issues, `{issue :started|:delivering}`: one
  that a commit closes is to deliver, whatever the others say."
  [own messages]
  (merge (into {} (for [m messages issue (issues-in own (worked-on m))] [issue :started]))
         (into {}
               (for [m messages
                     [_ closing] (re-seq closing-re m)
                     issue (issues-in own closing)]
                 [issue :delivering]))))

(defn changes
  "What to change to an issue, as [[question]] tells it, for it to be `wanted`: `{:add :remove}` labels and `:statuses`, those of
  its projects. It never goes back from delivering to started; closed, it is neither."
  [wanted {:keys [state labels known items]}]
  (let [[wanted-label wanted-status] ({:started started
                                       :delivering delivering}
                                      wanted)
        ours [started delivering]
        closed? (= "CLOSED" state)
        has? (fn [[label status]] (or (labels label) (some #(= status (:status %)) items)))
        move
        (fn [status leaves?]
          (for [{:keys [options]
                 :as item}
                items
                :when (and (options status) (not= status (:status item)) (leaves? (:status item)))]
            (assoc (select-keys item [:id :project :field]) :option (options status))))]
    (cond
      closed? {:add []
               :remove (filterv labels (map first ours))
               :statuses (vec (move done (set (map second ours))))}
      (or (nil? wanted) (and (= :started wanted) (or (has? delivering) (some labels waiting))))
      {:add []
       :remove []
       :statuses []}
      :else {:add (filterv #(and (known %) (not (labels %))) [wanted-label])
             :remove (filterv #(and (labels %) (not= wanted-label %)) (map first ours))
             :statuses (vec (move wanted-status #(not= done %)))})))

;; ********************************************************************************
;; *** GitHub
;; ********************************************************************************

(def ^:private question
  (str
   "query($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){"
   "started:label(name:\"" (first started)
   "\"){name} delivering:label(name:\"" (first delivering)
   "\"){name} issueOrPullRequest(number:$number){...on Issue{state labels(first:50){nodes{name}}"
   " projectItems(first:20){nodes{id project{id field(name:\"Status\"){"
   "...on ProjectV2SingleSelectField{id options{id name}}}}"
   " fieldValueByName(name:\"Status\"){...on ProjectV2ItemFieldSingleSelectValue{name}}}}}}}}"))

(def ^:private set-status
  (str
   "mutation($project:ID!,$item:ID!,$field:ID!,$option:String!){updateProjectV2ItemFieldValue(input:{"
   "projectId:$project,itemId:$item,fieldId:$field,value:{singleSelectOptionId:$option}}){"
   "projectV2Item{id}}}"))

(defn- parsed
  "The json `out`, `nil` when it is not one."
  [out]
  (try (json/parse-string out true) (catch Exception _ nil)))

(defn issue-of
  "What the `answer` of GitHub to the [[question]] says of an issue, `nil` for a pull request, or none."
  [answer]
  (let [{:keys [issueOrPullRequest]
         :as repository}
        (get-in answer [:data :repository])]
    (when-let [state (:state issueOrPullRequest)]
      {:state state
       :labels (set (map :name (get-in issueOrPullRequest [:labels :nodes])))
       :known (set (keep #(get-in repository [% :name]) [:started :delivering]))
       :items (for [{:keys [id project fieldValueByName]} (get-in issueOrPullRequest
                                                                  [:projectItems :nodes])]
                {:id id
                 :project (:id project)
                 :field (get-in project [:field :id])
                 :status (:name fieldValueByName)
                 :options (into {} (map (juxt :name :id)) (get-in project [:field :options]))})})))

(defn- update-issue!
  "Makes the issue `[owner repository number]` what is `wanted`; `gh` runs its arguments."
  [{:keys [normalln errorln]} gh [[owner repository number] wanted]]
  (let [repo (str owner "/" repository)
        shown (str "https://github.com/" repo "/issues/" number)
        ask #(gh "api" "graphql"
                 "-f" (str "query=" question)
                 "-f" (str "owner=" owner)
                 "-f" (str "name=" repository)
                 "-F" (str "number=" number))
        issue (issue-of (parsed (:out (ask))))
        {:keys [add remove statuses]} (when issue (changes wanted issue))
        answers (concat (when (seq (concat add remove))
                          [(apply gh
                                  "issue"
                                  "edit"
                                  (str number)
                                  "-R"
                                  repo
                                  (concat (mapcat (partial vector "--add-label") add)
                                          (mapcat (partial vector "--remove-label") remove)))])
                        (for [{:keys [id project field option]} statuses]
                          (gh "api" "graphql"
                              "-f" (str "query=" set-status)
                              "-f" (str "project=" project)
                              "-f" (str "item=" id)
                              "-f" (str "field=" field)
                              "-f" (str "option=" option))))
        refused (seq (doall (filter (complement :ok?) answers)))]
    (cond
      refused (errorln "Its label or its status is not up to date:" shown
                       "-" (:err (first refused)))
      (seq answers) (normalln "Issue" shown
                              "-" (if (= "CLOSED" (:state issue)) "closed" (name wanted))))))

(defn- own-repository
  "The repository of `dir` on GitHub, `owner/name`."
  [git]
  (second (re-find #"github\.com[:/]([\w.-]+/[\w.-]+?)(?:\.git)?$"
                   (str (:out (git "remote" "get-url" "origin"))))))

(defn- quietly
  "Runs `f`: whatever it throws is told, and does not fail the delivery."
  [{:keys [errorln]} f]
  (try (f) (catch Exception e (errorln "The issues are not up to date:" (ex-message e)))))

(defn work
  "The issues the commits of `range` cite, see [[cited]]; nothing is asked to GitHub. `git` runs its arguments in the project."
  [git range]
  (let [messages (str/split (str (:out (git "log" "--format=%B%x00" range))) #"\x00")]
    (when (some (partial re-find issue-re) messages)
      (when-let [own (own-repository git)] (cited own messages)))))

(defn update!
  "Makes each of the `issues`, `{issue wanted}`, what it is to be, or neither when closed."
  [printers gh issues]
  (quietly printers #(run! (partial update-issue! printers gh) (sort-by key issues))))

(defn- numbers [answer] (map :number (parsed (:out answer))))

(defn refresh!
  "Makes the issues of a project what its commits not in `base` say, those with a branch linked on GitHub being started, and
  takes the labels off the closed ones, whoever closed them."
  [printers gh git base]
  (quietly
   printers
   #(when-let [own (own-repository git)]
      (let
        [[owner repository] (str/split own #"/")
         linked
         (for
           [{:keys [number linkedBranches]}
            (get-in
             (parsed
              (:out
               (gh
                "api" "graphql"
                "-f"
                "query=query($owner:String!,$name:String!){repository(owner:$owner,name:$name){issues(states:OPEN,first:100,orderBy:{field:UPDATED_AT,direction:DESC}){nodes{number linkedBranches(first:1){totalCount}}}}}"
                "-f" (str "owner=" owner)
                "-f" (str "name=" repository))))
             [:data :repository :issues :nodes])
            :when (pos? (:totalCount linkedBranches 0))]
           number)
         closed
         (mapcat
          (fn [[label]]
            (numbers
             (gh "issue" "list" "-R" own "--state" "closed" "--label" label "--json" "number")))
          [started delivering])
         all (fn [wanted ns] (into {} (for [n ns] [[owner repository n] wanted])))]
        (update! printers
                 gh
                 (merge (all nil closed) (all :started linked) (work git (str base "..HEAD"))))))))
