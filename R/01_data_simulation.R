
# Importing packages --------------------------------------------------------------------------

pacman::p_load(
	dplyr,
	ggplot2,
	data.table,
	stringr
)

# Creating the data set from the Nation article -----------------------------------------------
#' Here, we take the regional inspection figures reported in the media to build the parameter
#' table for simulating our site level data. The figures come from National Construction
#' Authority (NCA) inspections carried out between 1 July 2025 and 2 April 2026, which covered
#' 21,282 construction sites across 14 regions. Of these, 9,264 sites (43.53 percent) met the
#' required standards and 12,018 were suspended for non compliance. The full report was tabled
#' in Parliament but is not available online, so we rely on the following reports of it.
#'
#' Sources
#'
#' 1. Nation (2026). The ticking time bomb: Nearly 60pc of buildings fail safety checks.
#'    https://nation.africa/kenya/news/the-ticking-time-bomb-nearly-60pc-of-buildings-fail-safety-checks-5652966
#'    Gives the national totals and the full site counts for five regions, namely Western
#'    (1,183 of 1,520), Mount Kenya (807 of 1,225), Nairobi (2,261 of 3,908), North Eastern
#'    (11 of 220) and Upper Eastern (53 of 355).
#'
#' 2. Nation (2026). Kenya's killer buildings: 100 collapses in 30 years, little accountability.
#'    https://nation.africa/kenya/news/kenya-s-killer-buildings-100-collapses-in-30-years-little-accountability-5670042
#'    Confirms the 14 regions, attributes the inspections to NCA and gives the compliance rate
#'    for every region to two decimal places, including South Nyanza and Lower Eastern, which
#'    the first article leaves out.
#'
#' 3. The Standard (2026). Kindiki moves to tackle rising building collapses.
#'    https://www.standardmedia.co.ke/national/article/2001563351/kindiki-moves-to-tackle-rising-building-collapses
#'    Confirms the national totals and the 14 regions.
#'
#' Assumption
#'
#' Site counts are only reported for five regions. The remaining 14,054 sites are shared
#' equally across the other nine regions, and the number of compliant sites in each of those
#' regions is the site count multiplied by its reported compliance rate. This reproduces the
#' national total of 9,264 compliant sites to within about one percent.

df_pars <- data.table(
	region = c(
		"Western", "Mount Kenya", "Nairobi", "North Eastern", "Upper Eastern", "Central Rift",
		"Coast", "Central Nyanza", "North Rift", "Central Eastern", "Kiambu", "Kajiado",
		"Lower Eastern", "South Nyanza"
	),
	inspected = c(1520L, 1225L, 3908L, 220L, 355L, rep(NA_integer_, 9)),
	compliant = c(1183L, 807L, 2261L, 11L, 53L, rep(NA_integer_, 9)),
	compliance_rate = c(
		0.7783, 0.6588, 0.5786, 0.0500, 0.1493, 0.1838,
		0.2025, 0.2068, 0.2964, 0.3288, 0.4394, 0.4830,
		0.5205, 0.5446
	)
) |> 
	_[, counts := fifelse(is.na(inspected), "Equal split", "Reported")] |> 
	_[, unreported := 21282L - sum(inspected, na.rm = TRUE)] |> 
	_[is.na(inspected), inspected := unreported[1] %/% .N + as.integer(seq_len(.N) <= unreported[1] %% .N)] |> 
	_[is.na(compliant), compliant := as.integer(round(inspected * compliance_rate))] |> 
	_[, !'unreported']

# Checking that our table matches the national totals of 21,282 sites and 9,264 compliant
df_pars[, .(sites = sum(inspected), compliant = sum(compliant), rate = sum(compliant) / sum(inspected))] 

# Simulating the site level data --------------------------------------------------------------
#' Here, we expand the regional table into one row per inspected site. Each region gets exactly
#' as many sites as it inspected, and within each region exactly the reported number of sites is
#' marked compliant, chosen at random. Compliance here is the site level outcome of the NCA
#' inspection, 1 for compliant and 0 for non compliant.

set.seed(2026)

df_sites <- copy(df_pars) |> 
	_[rep(seq_len(.N), inspected), .(region, n_compliant = compliant)] |>
	_[, compliant := sample(rep(c(1L, 0L), c(n_compliant[1], .N - n_compliant[1]))), by = region] |>
	_[sample(.N)] |>
	_[, site_id := .I] |>
	_[, .(site_id, region, compliant)]

# Checking that every region has the right number of sites and compliant sites
df_sites[, .(sites = .N, compliant = sum(compliant)), by = region] |>
	_[df_pars, on = "region", .(region, sites, i.inspected, compliant, i.compliant)]

# Simulating what the inspector observes on site ----------------------------------------------
#' Here, we add the conditions an NCA inspector can observe at each site. Each condition is 1 for
#' good practice and 0 for poor practice. For each condition, p_compliant is the probability of
#' good practice among compliant sites and p_noncompliant is the probability among non compliant
#' sites. The first four conditions change the concrete in later steps. The last three are
#' distractors, which follow compliance but have no effect on the concrete.
#'
#' No published data report how often each practice occurs at compliant and non compliant sites,
#' so these probabilities are our assumptions. Their direction follows the causes of collapse
#' reported by NCA and KIPPRA. The values for sand_washed are calibrated so that about 84 percent
#' of sites use unwashed sand, close to the 86.2 percent of Nairobi sand samples that exceeded the
#' allowable silt and clay content (Ngugi et al., 2014, https://doi.org/10.4236/ojce.2014.43022).

df_probs <- data.table(
	condition = c(
		"qualified_supervisor", "cement_verified", "sand_washed", "full_curing",
		"registered_contractor", "nca_board", "site_hoarding"
	),
	p_compliant = c(0.90, 0.85, 0.30, 0.80, 0.95, 0.90, 0.85),
	p_noncompliant = c(0.30, 0.35, 0.05, 0.25, 0.60, 0.40, 0.50),
	role = c(rep("affects concrete", 4), rep("distractor", 3))
)
fwrite(df_probs, "data/df_probs.csv", row.names = F)

# Drawing each condition for every site, using the probability that matches its compliance
df_probs |>
	purrr::pwalk(\(condition, p_compliant, p_noncompliant, ...) {
		set(
			df_sites,
			j = condition,
			value = rbinom(nrow(df_sites), 1L, fifelse(df_sites$compliant == 1L, p_compliant, p_noncompliant))
		)
	})

# Turning full curing into the curing days the strength model will use
df_sites[, curing_days := fifelse(full_curing == 1L, 28L, 7L)] |>
	_[, full_curing := NULL]

# Checking that the share of good practice in each group is close to the probabilities above
df_sites[, lapply(.SD, mean), by = compliant, .SDcols = df_probs[condition != "full_curing", condition]]

# Checking the overall share of sites using unwashed sand, which should be close to 0.84
df_sites[, mean(sand_washed == 0L)]

# Simulating the concrete strength at each site -----------------------------------------------
#' Here, we work out the strength of the concrete at each site. Every site begins at 33 MPa, the mean
#' strength of a C25 mix under Eurocode 2, which sets the mean 8 MPa above the grade. Each poor
#' practice then cuts the strength by a fixed share, open market cement and the lack of a qualified
#' supervisor by 15 percent each, short curing by 20 percent and unwashed sand by 10 percent. A small
#' random error reflects the normal scatter between cube tests. A site is substandard when its
#' strength falls below the C25 requirement of 25 MPa. The size of each cut is our assumption.

df_sites[, strength := 33 *
				 	fifelse(cement_verified == 0L, 0.85, 1) *
				 	fifelse(qualified_supervisor == 0L, 0.85, 1) *
				 	fifelse(curing_days == 7L, 0.80, 1) *
				 	fifelse(sand_washed == 0L, 0.90, 1) +
				 	rnorm(.N, 0, 3)] |>
	_[, substandard := as.integer(strength < 25)]

# Checking the share of substandard sites among compliant and non compliant sites
df_sites[, .(share_substandard = mean(substandard)), by = compliant]

# Saving the simulated site data --------------------------------------------------------------
#' Here, we save the simulated sites for the chapters. The observable conditions and the
#' substandard label are used in the mining. The compliant and strength columns are kept only for
#' checking results and not as features.

df_to_save <- copy(df_sites) |> 
	_[, .(
		site_id,
		region,
		qualified_supervisor,
		cement_verified,
		sand_washed,
		curing_days,
		registered_contractor,
		nca_board,
		site_hoarding,
		substandard,
		compliant,
		strength
	)]
fwrite(df_to_save, "data/simulated_sites.csv")

